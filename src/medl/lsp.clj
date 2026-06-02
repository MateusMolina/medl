(ns medl.lsp
  "A medl language server: JSON-RPC over stdio (LSP). `process` is a pure
  state transition so handlers are testable without real IO; `-main` wires it
  to stdin/stdout with Content-Length framing.

  Run: bb -m medl.lsp"
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [medl.analyze :as a])
  (:gen-class))

;; ---------------------------------------------------------------------------
;; message handling (pure)
;; ---------------------------------------------------------------------------

(defn- workspace
  "docs (uri -> {:text :index}) -> basename -> {:uri :index}."
  [docs]
  (reduce-kv (fn [m uri {:keys [index]}] (assoc m (:basename index) {:uri uri :index index}))
             {} docs))

(defn- resp [id result] {:jsonrpc "2.0" :id id :result result})
(defn- notify [method params] {:jsonrpc "2.0" :method method :params params})

(defn- diagnostics-notif [docs uri]
  (notify "textDocument/publishDiagnostics"
          {:uri uri :diagnostics (a/diagnostics (get-in docs [uri :index]) (workspace docs))}))

(def server-capabilities
  {:textDocumentSync 1
   :definitionProvider true
   :referencesProvider true
   :hoverProvider true
   :documentSymbolProvider true
   :renameProvider true
   :documentLinkProvider {:resolveProvider false}
   :completionProvider {:triggerCharacters ["[" "/" "|"]}})

(defn process
  "Handle one incoming message against `state` ({:docs {uri {:text :index}}}).
  Returns [new-state outgoing-messages]."
  [state {:keys [id method params]}]
  (let [docs (:docs state)
        uri  (get-in params [:textDocument :uri])
        ws   (workspace docs)
        idx  (get-in docs [uri :index])
        pos  (:position params)]
    (case method
      "initialize"
      [state [(resp id {:capabilities server-capabilities
                        :serverInfo {:name "medl-lsp" :version "0.1.0"}})]]

      ("initialized" "exit") [state []]
      "shutdown" [state [(resp id nil)]]

      "textDocument/didOpen"
      (let [text  (get-in params [:textDocument :text])
            state (assoc-in state [:docs uri] {:text text :index (a/index uri text)})]
        [state [(diagnostics-notif (:docs state) uri)]])

      "textDocument/didChange"
      (let [text  (-> params :contentChanges last :text)
            state (assoc-in state [:docs uri] {:text text :index (a/index uri text)})]
        [state [(diagnostics-notif (:docs state) uri)]])

      "textDocument/didClose"
      [(update state :docs dissoc uri) []]

      "textDocument/definition"     [state [(resp id (or (a/definition idx ws pos) []))]]
      "textDocument/references"     [state [(resp id (or (a/references idx ws pos) []))]]
      "textDocument/hover"          [state [(resp id (a/hover idx ws pos))]]
      "textDocument/documentSymbol" [state [(resp id (a/document-symbols idx))]]
      "textDocument/completion"     [state [(resp id (a/completion idx ws pos))]]
      "textDocument/rename"         [state [(resp id {:changes (a/rename idx ws pos (:newName params))})]]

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

(defn -main [& _]
  (let [in  System/in
        out System/out
        state (atom {:docs {}})]
    (loop []
      (when-let [msg (read-message in)]
        (let [[st outs] (process @state msg)]
          (reset! state st)
          (doseq [o outs :when o] (write-message out o)))
        (when-not (= "exit" (:method msg)) (recur))))))
