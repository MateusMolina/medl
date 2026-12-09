;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.lsp
  "A medl language server: JSON-RPC over stdio (LSP). `process` is a pure
  state transition so handlers are testable without real IO; `serve` wires it
  to a pair of streams with Content-Length framing, as `medl lsp` runs it on
  stdin and stdout (@cli/lsp-run).

  Run: bb medl lsp, or bb -m medl.lsp"
  (:require [cheshire.core :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [medl.analyze :as a]
            [medl.queries :as qs])
  (:gen-class))

;; ---------------------------------------------------------------------------
;; message handling (pure)
;; ---------------------------------------------------------------------------

(defn- workspace
  "Build `basename -> [{:uri :index} ...]` from open buffers (`:docs`) and the
  files scanned at `initialize` (`:scanned`). An open buffer overrides a scanned
  file with the same path; same-named files in different directories coexist in
  one basename bucket. An open buffer with no file is in no workspace
  (@lsp/lsp-workspace)."
  [{:keys [docs scanned]}]
  (let [entry  (fn [open?] (fn [[uri {:keys [index]}]] (cond-> {:uri uri :index index} open? (assoc :open true))))
        docs    (filter (fn [[uri]] (str/starts-with? (str uri) "file:")) docs)
        deduped (->> (concat (map (entry false) scanned) (map (entry true) docs))
                     (reduce (fn [m e]
                               (let [k (:segs (:index e))]
                                 (if (and (contains? m k) (not (:open e))) m (assoc m k e))))
                             {})
                     vals)]
    (reduce (fn [m e] (update m (:basename (:index e)) (fnil conj []) e)) {} deduped)))

(defn- file-uri [^java.io.File f] (str (.toUri (.toPath (.getAbsoluteFile f)))))

(defn- doc-file? [^java.io.File f]
  (and (.isFile f) (re-find #"(?i)\.(medl|md)$" (.getName f))))

(defn- scan-root
  "Index every document under the root folder, as `uri -> {:index}`, so a
  reference resolves against documents never opened (@lsp/lsp-workspace)."
  [^java.io.File dir]
  (when (and dir (.isDirectory dir))
    ;; documents index independently, on as many threads as there are cores
    (into {} (pmap (fn [f] [(file-uri f) {:index (a/index (file-uri f) (slurp f))}])
                   (filter doc-file? (file-seq dir))))))

(defn- under? [^java.io.File dir ^java.io.File f]
  (and dir f (.startsWith (.toPath (.getCanonicalFile f)) (.toPath (.getCanonicalFile dir)))))

(defn- resp [id result] {:jsonrpc "2.0" :id id :result result})
(defn- notify [method params] {:jsonrpc "2.0" :method method :params params})

(defn- all-diagnostics
  "Diagnostics for every open buffer. Any index change can resolve or break a ref
  in another open doc, so all of them are republished, not just the changed one
  (@lsp/lsp-refresh)."
  [state]
  (let [ws (workspace state)]
    (mapv (fn [[uri {:keys [index]}]]
            (notify "textDocument/publishDiagnostics"
                    {:uri uri
                     :diagnostics (if (str/starts-with? (str uri) "file:")
                                    (into (a/diagnostics index ws) (qs/diagnostics index))
                                    (a/diagnostics-alone index))}))
          (:docs state))))

(defn- rescan
  "Re-read one file of the root folder into `:scanned`, or drop it when gone, so
  a closed, saved, created or deleted file is seen as it is on disk now
  (@lsp/lsp-refresh)."
  [state uri]
  (let [f (try (java.io.File. (java.net.URI. uri)) (catch Exception _ nil))]
    (if (and f (doc-file? f) (under? (:root state) f))
      (assoc-in state [:scanned uri] {:index (a/index uri (slurp f))})
      (update state :scanned dissoc uri))))

(def server-capabilities
  {:textDocumentSync {:openClose true :change 1}
   :definitionProvider true
   :referencesProvider true
   :hoverProvider true
   :documentSymbolProvider true
   :foldingRangeProvider true
   :renameProvider true
   :completionProvider {:triggerCharacters ["@" "/" "[" " "]}
   :codeActionProvider {:codeActionKinds ["quickfix"]}})

(defn process
  "Handle one incoming message against `state` ({:docs {uri {:text :index}}}).
  Returns [new-state outgoing-messages]."
  [state {:keys [id method params]}]
  (let [docs (:docs state)
        uri  (get-in params [:textDocument :uri])
        ws   (workspace state)
        idx  (get-in docs [uri :index])
        pos  (:position params)]
    (case method
      "initialize"
      (let [root (some-> (or (:rootUri params) (some-> params :workspaceFolders first :uri))
                         (#(try (java.io.File. (java.net.URI. %)) (catch Exception _ nil))))
            scanned (try (scan-root root) (catch Exception _ nil))]
        [(assoc state :scanned (or scanned {}) :root root
                      :settings {:ref-style (get-in params [:initializationOptions :refStyle])
                                  :hover-block (true? (get-in params [:initializationOptions :hoverBlock]))})
         [(resp id {:capabilities server-capabilities
                    :serverInfo {:name "medl-lsp" :version "0.1.0"}})]])

      ("textDocument/didOpen" "textDocument/didChange")
      (let [text  (if (= method "textDocument/didOpen")
                    (get-in params [:textDocument :text])
                    (-> params :contentChanges last :text))
            state (assoc-in state [:docs uri] {:text text :index (a/index uri text)})]
        [state (all-diagnostics state)])

      "textDocument/didClose"
      (let [state (-> state (update :docs dissoc uri) (rescan uri))]
        [state (into [(notify "textDocument/publishDiagnostics" {:uri uri :diagnostics []})]
                     (all-diagnostics state))])

      "workspace/didChangeWatchedFiles"
      (let [state (reduce rescan state (map :uri (:changes params)))]
        [state (all-diagnostics state)])

      "textDocument/definition"     [state [(resp id (or (a/definition idx ws pos) []))]]
      "textDocument/references"     [state [(resp id (or (a/references idx ws pos (get-in params [:context :includeDeclaration])) []))]]
      "textDocument/hover"          [state [(resp id (a/hover idx ws pos {:hover-block (get-in state [:settings :hover-block])}))]]
      "textDocument/documentSymbol" [state [(resp id (a/document-symbols idx))]]
      "textDocument/foldingRange"   [state [(resp id (a/folding-ranges idx))]]
      "textDocument/completion"     [state [(resp id (a/completion idx ws pos (:settings state)))]]
      "textDocument/codeAction"     [state [(resp id (a/code-actions idx ws (get-in params [:context :diagnostics])))]]
      "textDocument/rename"         [state [(resp id (some->> (a/rename idx ws pos (:newName params)) (hash-map :changes)))]]

      ;; `initialized`, `shutdown`, and any other request: an empty answer
      [state (when id [(resp id nil)])])))

;; ---------------------------------------------------------------------------
;; stdio transport
;; ---------------------------------------------------------------------------

(defn- read-line* [^java.io.InputStream in]
  (let [sb (StringBuilder.)]
    (loop []
      (let [c (.read in)]
        (cond
          (= c -1) (when (pos? (.length sb)) (.toString sb))
          (= c 13) (do (.read in) (.toString sb))   ; CR, consume following LF
          (= c 10) (.toString sb)
          :else    (do (.append sb (char c)) (recur)))))))

(defn- read-message [^java.io.InputStream in]
  (loop [headers {}]
    (let [line (read-line* in)]
      (cond
        (nil? line) nil
        (str/blank? line)
        (when-let [n (some-> (get headers "content-length") Integer/parseInt)]
          (let [buf (byte-array n)]
            (loop [off 0]
              (when (< off n)
                (let [r (.read in buf off (- n off))]
                  (when (pos? r) (recur (+ off r))))))
            (json/parse-string (String. buf "UTF-8") true)))
        :else
        (let [[k v] (str/split line #":\s*" 2)]
          (recur (assoc headers (str/lower-case k) v)))))))

(defn- write-message [^java.io.OutputStream out m]
  (let [b (.getBytes (json/generate-string m) "UTF-8")]
    (.write out (.getBytes (str "Content-Length: " (alength b) "\r\n\r\n") "UTF-8"))
    (.write out b)
    (.flush out)))

(defn serve
  "Answer the messages read from `in` on `out` until the `exit` notification or
  the end of `in`, writing nothing else; the exit status, 0 when a `shutdown`
  request came before and 1 otherwise (@cli/lsp-run, @cli/lsp-exit)."
  [in out]
  (loop [state {:docs {}}, shut? false]
    (let [msg (read-message in)]
      (if (or (nil? msg) (= "exit" (:method msg)))
        (if shut? 0 1)
        (let [[st outs] (process state msg)]
          (doseq [o outs :when o] (write-message out o))
          (recur st (or shut? (= "shutdown" (:method msg)))))))))

(defn -main [& _]
  (System/exit (serve System/in System/out)))