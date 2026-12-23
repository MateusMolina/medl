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

(deftest completion-triggers-inside-a-reference-group
  (let [[_ [r]] (lsp/process {:docs {}} {:id 1 :method "initialize" :params {}})
        trig (set (get-in r [:result :capabilities :completionProvider :triggerCharacters]))]
    (is (contains? trig "@"))
    (is (contains? trig "[") "`@[` opens a group: completion is asked for its first item")
    (is (contains? trig " ") "a space inside `@[…]` starts the next item: completion is asked for it")
    (is (contains? trig ":") "`@t::` starts a tag-filtered reference: completion is asked for it")))

(deftest folding-range-request
  (let [s (open {:docs {}} "file:///parser.medl" "spec/parser.medl")
        [_ [r]] (lsp/process s {:id 11 :method "textDocument/foldingRange"
                                :params {:textDocument {:uri "file:///parser.medl"}}})]
    (is (seq (:result r)) "a real spec yields foldable section ranges")
    (is (every? #(and (contains? % :startLine) (< (:startLine %) (:endLine %)))
                (:result r)))))

(deftest requests-on-a-document-never-opened
  (testing "a request for a document the server does not hold answers none, without failing"
    (let [uri "file:///never.medl"
          pos {:line 0 :character 0}
          ask (fn [method & [params]]
                (let [[_ [r]] (lsp/process {:docs {}} {:id 1 :method method
                                                       :params (merge {:textDocument {:uri uri} :position pos} params)})]
                  (:result r)))]
      (is (empty? (ask "textDocument/definition")))
      (is (empty? (ask "textDocument/references" {:context {:includeDeclaration true}})))
      (is (nil? (ask "textDocument/hover")))
      (is (empty? (ask "textDocument/completion")))
      (is (nil? (ask "textDocument/rename" {:newName "z"})))
      (is (empty? (ask "textDocument/documentSymbol"))))))

(deftest didopen-publishes-diagnostics
  (let [[_ outs] (lsp/process {:docs {}}
                              {:method "textDocument/didOpen"
                               :params {:textDocument {:uri "file:///d.md"
                                                       :text "bad @nope."}}})]
    (is (= "textDocument/publishDiagnostics" (:method (first outs))))
    (is (seq (get-in (first outs) [:params :diagnostics])))))

(deftest end-to-end-cross-document-definition
  (testing "open the real specs and jump from a @block/... ref into block.medl"
    (let [s (-> {:docs {}}
                (open "file:///block.medl" "spec/block.medl")
                (open "file:///lsp.medl" "spec/lsp.medl"))
          ;; locate a cross-document ref token in lsp.medl
          lsp-idx (a/index "file:///lsp.medl" (slurp "spec/lsp.medl"))
          xref (first (filter #(some (fn [t] (= "block" (namespace t))) (:targets %))
                              (:refs lsp-idx)))
          [_ [r]] (lsp/process s {:id 7 :method "textDocument/definition"
                                  :params {:textDocument {:uri "file:///lsp.medl"}
                                           :position (:start (:range xref))}})]
      (is (= "file:///block.medl" (-> r :result first :uri))))))

(deftest rooturi-scan-resolves-unopened-doc
  (testing "an @analysis/... ref resolves against the scanned root, target never opened"
    (let [root (.toString (.toURI (java.io.File. "spec")))
          s0   (first (lsp/process {:docs {}}
                                   {:id 1 :method "initialize" :params {:rootUri root}}))
          s    (open s0 "file:///lsp.medl" "spec/lsp.medl")
          lsp-idx (a/index "file:///lsp.medl" (slurp "spec/lsp.medl"))
          xref (first (filter #(some (fn [t] (= "analysis" (namespace t))) (:targets %))
                              (:refs lsp-idx)))
          [_ [r]] (lsp/process s {:id 7 :method "textDocument/definition"
                                  :params {:textDocument {:uri "file:///lsp.medl"}
                                           :position (:start (:range xref))}})]
      (is (seq (:result r)) "resolves even though analysis.medl was never opened")
      (is (re-find #"analysis" (-> r :result first :uri))))))

(deftest hover-over-section-ref
  (let [[s _] (lsp/process {:docs {}} {:method "textDocument/didOpen"
                                       :params {:textDocument {:uri "file:///w.medl"
                                                               :text "## Escalation\n::escalation\n\nSee @escalation.\n"}}})
        idx (get-in s [:docs "file:///w.medl" :index])
        ;; the ref whose single target is the same-doc :escalation section
        r (first (filter #(= [:escalation] (:targets %)) (:refs idx)))
        [_ [resp]] (lsp/process s {:id 9 :method "textDocument/hover"
                                   :params {:textDocument {:uri "file:///w.medl"}
                                            :position (:start (:range r))}})]
    (is (re-find #"Escalation" (get-in resp [:result :contents :value])))))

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
                                          :contentChanges [{:text "[:def::x] X"}]}})]
    (is (= [] (diags-for outs a)) "defining ::x in b clears the squiggle in a")))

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
      (spit fb "[:def::x] X")
      (let [[s2 outs] (lsp/process s {:method "workspace/didChangeWatchedFiles"
                                      :params {:changes [{:uri b :type 1}]}})]
        (is (= [] (diags-for outs a)))
        (testing "closing a buffer keeps its on-disk content, not the initialize-time scan"
          (let [[s3 _]    (lsp/process s2 {:method "textDocument/didOpen"
                                           :params {:textDocument {:uri b :text "[:def::x] X"}}})
                [_ outs3] (lsp/process s3 {:method "textDocument/didClose"
                                           :params {:textDocument {:uri b}}})]
            (is (= [] (diags-for outs3 a)) "x still resolves after b is closed")))))
    (testing "a deleted file stops resolving"
      (spit fb "[:def::x] X")
      (let [[s4 outs4] (lsp/process s {:method "workspace/didChangeWatchedFiles"
                                       :params {:changes [{:uri b :type 1}]}})
            _          (is (= [] (diags-for outs4 a)) "resolves while b exists")
            _          (.delete fb)
            [_ outs]   (lsp/process s4 {:method "workspace/didChangeWatchedFiles"
                                        :params {:changes [{:uri b :type 3}]}})]
        (is (seq (diags-for outs a)))))))

;; --- framing over standard input: what the corpus cannot vary, as its runner
;; frames every message itself with CRLF header lines in one write

(defn- trickle
  "An input stream over `s` that hands over at most one byte per read, as a
  pipe may."
  [^String s]
  (let [in (java.io.ByteArrayInputStream. (.getBytes s "UTF-8"))]
    (proxy [java.io.InputStream] []
      (read
        ([] (.read in))
        ([^bytes b off len] (.read in b off (min 1 len)))))))

(deftest framing
  (let [read-message #'lsp/read-message
        body "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"x\"}"
        frame (fn [eol] (str "Content-Length: " (count body) eol "Content-Type: application/vscode-jsonrpc; charset=utf-8" eol eol body))]
    (testing "header lines may end in CRLF or LF alone"
      (is (= {:jsonrpc "2.0" :id 1 :method "x"} (read-message (java.io.ByteArrayInputStream. (.getBytes (frame "\r\n") "UTF-8")))))
      (is (= {:jsonrpc "2.0" :id 1 :method "x"} (read-message (java.io.ByteArrayInputStream. (.getBytes (frame "\n") "UTF-8"))))))
    (testing "a body that arrives a byte at a time is read whole"
      (is (= {:jsonrpc "2.0" :id 1 :method "x"} (read-message (trickle (frame "\r\n"))))))
    (testing "the end of input gives no message"
      (is (nil? (read-message (java.io.ByteArrayInputStream. (byte-array 0))))))))
