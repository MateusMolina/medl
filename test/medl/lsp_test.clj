(ns medl.lsp-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.analyze :as a]
            [medl.lsp :as lsp]))

(defn- open [state uri path]
  (first (lsp/process state {:method "textDocument/didOpen"
                             :params {:textDocument {:uri uri :text (slurp path)}}})))

(deftest initialize-advertises-capabilities
  (let [[_ [r]] (lsp/process {:docs {}} {:id 1 :method "initialize" :params {}})]
    (is (true? (get-in r [:result :capabilities :definitionProvider])))
    (is (true? (get-in r [:result :capabilities :hoverProvider])))
    (is (true? (get-in r [:result :capabilities :foldingRangeProvider]))
        "folding is advertised so VS Code can collapse sections (disc002 issue 1.2)")))

(deftest folding-range-request
  (let [s (open {:docs {}} "file:///proposal.md" "spec/proposal.medl")
        [_ [r]] (lsp/process s {:id 11 :method "textDocument/foldingRange"
                                :params {:textDocument {:uri "file:///proposal.md"}}})]
    (is (seq (:result r)) "the real proposal yields foldable section ranges")
    (is (every? #(and (contains? % :startLine) (< (:startLine %) (:endLine %)))
                (:result r)))))

(deftest completion-and-goto-in-attribute-map
  (testing "an `@` ref inside an EDN attribute map gets completion and goto via the server"
    (let [uri  "file:///am.medl"
          text (str "{:title \"D\"}\n\n# A\n{#a}\n\n[:rel {:from @a}]\n\n# B\n{#b}\n")
          s    (first (lsp/process {:docs {}} {:method "textDocument/didOpen"
                                               :params {:textDocument {:uri uri :text text}}}))
          pos  {:line 5 :character 14}              ; on @a inside {:from @a}
          [_ [c]] (lsp/process s {:id 1 :method "textDocument/completion"
                                  :params {:textDocument {:uri uri} :position pos}})
          [_ [d]] (lsp/process s {:id 2 :method "textDocument/definition"
                                  :params {:textDocument {:uri uri} :position pos}})]
      (is (some #(= "a" (:label %)) (:result c)) "completion fires inside the attribute map")
      (is (= 3 (-> d :result first :range :start :line)) "goto resolves from inside the attribute map"))))

(deftest didopen-publishes-diagnostics
  (let [[_ outs] (lsp/process {:docs {}}
                              {:method "textDocument/didOpen"
                               :params {:textDocument {:uri "file:///d.md"
                                                       :text "{:title \"D\"}\n\nbad @nope."}}})]
    (is (= "textDocument/publishDiagnostics" (:method (first outs))))
    (is (seq (get-in (first outs) [:params :diagnostics])))))

(deftest end-to-end-cross-document-definition
  (testing "open the real specs and jump from a @proposal/... ref into proposal.md"
    (let [s (-> {:docs {}}
                (open "file:///proposal.md" "spec/proposal.medl")
                (open "file:///lsp.medl" "spec/lsp.medl"))
          ;; locate a cross-document ref token in lsp.medl
          lsp-idx (a/index "file:///lsp.medl" (slurp "spec/lsp.medl"))
          xref (first (filter #(some (fn [t] (= "proposal" (namespace t))) (:targets %))
                              (:refs lsp-idx)))
          [_ [r]] (lsp/process s {:id 7 :method "textDocument/definition"
                                  :params {:textDocument {:uri "file:///lsp.medl"}
                                           :position (:start (:range xref))}})]
      (is (= "file:///proposal.md" (-> r :result first :uri))))))

(deftest rooturi-scan-resolves-unopened-doc
  (testing "a @proposal/... ref resolves against the scanned root, target never opened"
    (let [root (.toString (.toURI (java.io.File. "spec")))
          s0   (first (lsp/process {:docs {}}
                                   {:id 1 :method "initialize" :params {:rootUri root}}))
          s    (open s0 "file:///lsp.medl" "spec/lsp.medl")
          lsp-idx (a/index "file:///lsp.medl" (slurp "spec/lsp.medl"))
          xref (first (filter #(some (fn [t] (= "proposal" (namespace t))) (:targets %))
                              (:refs lsp-idx)))
          [_ [r]] (lsp/process s {:id 7 :method "textDocument/definition"
                                  :params {:textDocument {:uri "file:///lsp.medl"}
                                           :position (:start (:range xref))}})]
      (is (seq (:result r)) "resolves even though proposal.medl was never opened")
      (is (re-find #"proposal" (-> r :result first :uri))))))

(deftest hover-over-real-ref
  (let [s (open {:docs {}} "file:///workflow.medl" "spec/workflow.medl")
        idx (get-in s [:docs "file:///workflow.medl" :index])
        ;; first ref whose single target is the same-doc :traceability section
        r (first (filter #(= [:traceability] (:targets %)) (:refs idx)))
        [_ [resp]] (lsp/process s {:id 9 :method "textDocument/hover"
                                   :params {:textDocument {:uri "file:///workflow.medl"}
                                            :position (:start (:range r))}})]
    (is (re-find #"Traceability" (get-in resp [:result :contents :value])))))

;; @disc010/iss-lsp-stale — diagnostics follow the workspace, not just the edited buffer

(defn- diags-for [outs uri]
  (some #(when (= uri (get-in % [:params :uri])) (get-in % [:params :diagnostics])) outs))

(deftest edit-in-one-doc-republishes-the-others
  (let [a "file:///a.medl" b "file:///b.medl"
        [s _]    (lsp/process {:docs {}} {:method "textDocument/didOpen"
                                          :params {:textDocument {:uri a :text "See @x."}}})
        [s outs] (lsp/process s {:method "textDocument/didOpen"
                                 :params {:textDocument {:uri b :text "nothing"}}})
        _        (is (seq (diags-for outs a)) "@x unresolved while nothing defines it")
        [_ outs] (lsp/process s {:method "textDocument/didChange"
                                 :params {:textDocument {:uri b}
                                          :contentChanges [{:text "[:def {#x}] X"}]}})]
    (is (= [] (diags-for outs a)) "defining #x in b clears the squiggle in a")))

(deftest close-and-watch-rescan-from-disk
  (let [dir (doto (java.io.File/createTempFile "medl" "") (.delete) (.mkdirs))
        fb  (java.io.File. dir "b.medl")
        a   (.toString (.toURI (java.io.File. dir "a.medl")))
        b   (.toString (.toURI fb))
        [s _] (lsp/process {:docs {}} {:id 1 :method "initialize"
                                       :params {:rootUri (.toString (.toURI dir))}})
        [s _] (lsp/process s {:method "textDocument/didOpen"
                              :params {:textDocument {:uri a :text "See @x."}}})]
    (testing "a file created after initialize is seen via didChangeWatchedFiles"
      (spit fb "[:def {#x}] X")
      (let [[s2 outs] (lsp/process s {:method "workspace/didChangeWatchedFiles"
                                      :params {:changes [{:uri b :type 1}]}})]
        (is (= [] (diags-for outs a)))
        (testing "closing a buffer keeps its on-disk content, not the initialize-time scan"
          (let [[s3 _]    (lsp/process s2 {:method "textDocument/didOpen"
                                           :params {:textDocument {:uri b :text "[:def {#x}] X"}}})
                [_ outs3] (lsp/process s3 {:method "textDocument/didClose"
                                           :params {:textDocument {:uri b}}})]
            (is (= [] (diags-for outs3 a)) "x still resolves after b is closed")))))
    (testing "a deleted file stops resolving"
      (spit fb "[:def {#x}] X")
      (let [[s4 outs4] (lsp/process s {:method "workspace/didChangeWatchedFiles"
                                       :params {:changes [{:uri b :type 1}]}})
            _          (is (= [] (diags-for outs4 a)) "resolves while b exists")
            _          (.delete fb)
            [_ outs]   (lsp/process s4 {:method "workspace/didChangeWatchedFiles"
                                        :params {:changes [{:uri b :type 3}]}})]
        (is (seq (diags-for outs a)))))))
