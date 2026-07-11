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
  (let [s (open {:docs {}} "file:///proposal.md" "spec/proposal.medl")
        idx (get-in s [:docs "file:///proposal.md" :index])
        ;; first ref whose single target is the same-doc :blocks section
        r (first (filter #(= [:blocks] (:targets %)) (:refs idx)))
        [_ [resp]] (lsp/process s {:id 9 :method "textDocument/hover"
                                   :params {:textDocument {:uri "file:///proposal.md"}
                                            :position (:start (:range r))}})]
    (is (re-find #"Blocks" (get-in resp [:result :contents :value])))))
