;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.corpus-test
  "Runner for the conformance corpus under `test/corpus/` (@workflow/test). The
  corpus is plain data, independent of this implementation; this namespace is
  the one adapter between the two. It runs as one test per component of the
  specification, `conformance-<doc>`, each the cases that satisfy a
  requirement of that document. Case shapes, discovered by the files a case
  directory contains:

    input.medl + expected.edn   a *document* case: (= (parse input) expected)
    cases.edn                   a *parse* vector: per case, parse :input, then
                                :expect    the first block of its tag matches
                                :doc       the whole document matches
                                :contains  some block of the document matches
                                :diagnostics     a diagnostic matching each
                                                 {:line :col :severity :kind :data}
                                                 on the keys it lists
                                :no-diagnostics  no diagnostic at all
                                :no-other-diagnostics  no diagnostic beyond
                                                 those :diagnostics lists
                                :glued     exactly these glued names reported,
                                           [{:line :col :name} …]
    *.medl + expected.edn       a *workspace* case: every `.medl` under the case,
                                at its path from there, resolved together
                                (@analysis/resolved-workspace); expected.edn maps
                                a path to {:marks {target [child …]}, the children
                                analysis adds to the first reference of each
                                target; :doc, a pattern for the resolved document;
                                :glued, the names of the glued diagnostics
                                analysis gives back}
    query.edn                   a *query* vector: per case, the workspace of
                                :files (path → text), resolved
                                (@analysis/resolved-workspace) and queried
                                (@query/queried-workspace); :adds, the children
                                the pass adds to each query block, in the
                                order of the documents' paths and then of
                                their blocks, nothing added elsewhere and
                                nothing else changed; :docs, a pattern for a
                                queried document by its path
    cli.edn                     a *cli* vector: per case, run `medl` on :args,
                                each after the first a path in a fresh directory
                                holding :files; compare :exit/:exit-not, the one
                                EDN form stdout holds (:out), and which stream
                                is empty (:out-empty, :err-empty) or not (:err-some);
                                :err-lines, how many lines of stderr are not blank;
                                with :stdin, LSP messages framed on standard
                                input, and :messages, the LSP messages standard
                                output must frame and nothing else
    lsp.edn                     an *lsp* vector: per case, a server started on
                                a fresh root folder holding :files, driven by
                                :steps of LSP messages (see `run-lsp`); with
                                :capabilities, the exact set `initialize`
                                advertises; with :triggers, characters it
                                advertises as asking for completion
    highlight.edn               a *highlight* vector: per case, every editor
                                grammar (@highlight/highlighter) classes :input,
                                well-formed (@highlight/well-formed) when the case
                                satisfies @highlight/highlight-class; compare :spans, the
                                runs of one class (see `spans`), the characters
                                of :ignore left out
    commits.edn, trace.edn,     the workflow's vectors (@workflow): commit checks
    open.edn, withdraw.edn,     (a case's :config merged over the file's; :merge
                                true when the change joins others, as a merge does),
    lint.edn, indexer.edn       traceability (over the medl text an indexer
                                prints, :index), open requirements (with the
                                message of the last unfold, :last-unfold, and
                                the project's :former-names), stale inspections,
                                a requirement's text, and the document medl's
                                indexer prints for :files written to a fresh
                                directory
    report.edn                  a workflow *tool* run in a fresh git repository
                                holding :files, after the :commits ({:message
                                :files}) made in order: `trace`, `impl-test`,
                                `check-complete`, `check-change`, or
                                `check-commit` on :message with every file
                                staged; compare :exit,
                                and for each needle vector of :lines, some line
                                it prints holds them all

  With the environment variable MEDL_COMMAND set (`target/medl`, the native
  command `bb native` builds, or `bb medl`), the cli and lsp cases run that
  command, `lsp` added for a server, in place of this implementation in
  process.

  In a pattern, `_` matches any value.
  Positions in the corpus are 1-based, as an editor shows them; this parser
  reports them 0-based."
  (:require [clojure.test :as t :refer [deftest testing is]]
            [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.java.shell :as sh]
            [cheshire.core :as json]
            [medl.parser :as p]
            [medl.query :as q]
            [medl.analyze :as a]
            [medl.lsp :as lsp]
            [medl.queries :as qs]
            [medl.workflow :as wf]
            [medl.cli :as cli]))

(def ^:private root
  "The corpus: the folder the project's `test` area declares (workflow.edn)."
  (let [areas (:areas (edn/read-string (slurp "workflow.edn")))]
    (io/file (str/replace (first (:test areas)) #"/\*\*$" ""))))

(defn- read-edn [f] (edn/read-string {:default tagged-literal} (slurp f)))

;; --- components ----------------------------------------------------------------
;;
;; The corpus runs as one test per component of the specification, a document of
;; spec/ (#26): each test runs the cases that satisfy a requirement of its
;; document, so a case that satisfies requirements of two runs under both.

(def ^:private ^:dynamic *component*
  "The specification document whose cases run, or nil for every case."
  nil)

(defn- for-component?
  "Does a case satisfying `satisfy` ([doc/id …]) run for `*component*`?"
  [satisfy]
  (or (nil? *component*) (boolean (some #(= *component* (namespace (keyword %))) satisfy))))

(defn- read-cases
  "The cases of a case file for `*component*`: a vector of cases, or a map
  holding them under :cases."
  [f]
  (let [x (read-edn f)
        keep (fn [cases] (vec (filter #(for-component? (:satisfy %)) cases)))]
    (if (map? x) (update x :cases keep) (keep x))))

(defn- medl-files
  "Every `.medl` file under `dir`, recursively, as {relative-path File}."
  [dir]
  (into {}
        (for [f (file-seq dir)
              :when (and (.isFile f) (str/ends-with? (.getName f) ".medl"))]
          [(-> (.relativize (.toPath dir) (.toPath f)) str (str/replace "\\" "/")) f])))

;; --- patterns ----------------------------------------------------------------

(defn- matches?
  "Does `v` match pattern `pat`? `_` matches anything; vectors (blocks
  included) match element by element; maps on the same keys."
  [pat v]
  (cond
    (= '_ pat) true
    (and (map? pat) (map? v))
    (and (= (set (keys pat)) (set (keys v)))
         (every? (fn [[k pv]] (matches? pv (get v k))) pat))
    (and (vector? pat) (vector? v))
    (and (= (count pat) (count v)) (every? true? (map matches? pat v)))
    (and (seq? pat) (seq? v))
    (and (= (count pat) (count v)) (every? true? (map matches? pat v)))
    :else (= pat v)))


(defn- all-blocks [tree] (q/blocks tree))

;; --- parse case ----------------------------------------------------------------

(defn- diag-matches? [want {:keys [line col] :as d}]
  (and (or (nil? (:line want)) (= (:line want) (inc line)))
       (or (nil? (:col want)) (= (:col want) (inc col)))
       (every? (fn [k] (or (not (contains? want k)) (matches? (get want k) (get d k)))) [:severity :kind :data])))

(defn- run-cases [file]
  (doseq [{:keys [name input expect doc contains diagnostics no-diagnostics no-other-diagnostics] :as c} (read-cases file)]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [{:keys [tree] ds :diagnostics} (p/parse* input)
            tree (p/normalize tree)]
        (when expect
          (is (matches? (p/normalize expect) (first (q/blocks tree (first expect))))
              (str "expect, got " (pr-str (first (q/blocks tree (first expect)))))))
        (when doc
          (is (matches? (p/normalize doc) tree) (str "doc, got " (pr-str tree))))
        (when contains
          (is (some #(matches? (p/normalize contains) %) (all-blocks tree))
              (str "contains, got " (pr-str tree))))
        (doseq [want diagnostics]
          (is (some #(diag-matches? want %) ds) (str "diagnostic " want ", got " (pr-str ds))))
        (when no-diagnostics
          (is (empty? ds) (str "no diagnostic, got " (pr-str ds))))
        (when no-other-diagnostics
          (is (= (count diagnostics) (count ds)) (str "only the diagnostics listed, got " (pr-str ds))))
        (when (contains? c :glued)
          (let [got (set (for [{:keys [line col kind data]} ds :when (= :glued kind)]
                           {:line (inc line) :col (inc col) :name data}))]
            (is (= (set (:glued c)) got) (str "glued, got " (pr-str got)))))))))

;; --- query case --------------------------------------------------------------

(defn- query-adds
  "The children `after`, the queried form of the resolved block `before`, adds
  to each query block in it, in the order its blocks come: [[child …] …]; or
  ::changed when `after` differs from `before` by more than that."
  [before after]
  (let [n (count before)]
    (if-not (and (vector? after) (<= n (count after)) (= (first before) (first after))
                 (or (= :query (first before)) (= n (count after))))
      ::changed
      (let [inner (for [i (range 1 n)
                        :let [b (nth before i) a (nth after i)]]
                    (if (q/block? b) (query-adds b a) (if (= b a) [] ::changed)))]
        (if (some #{::changed} inner)
          ::changed
          (vec (concat (when (= :query (first before)) [(subvec after n)])
                       (apply concat inner))))))))

(defn- run-query [file]
  (doseq [{:keys [name files adds docs]} (read-cases file)]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [paths  (sort-by identity q/string-compare (keys files))
            parsed (mapv #(into [:doc [:path %]] (rest (p/parse (get files %)))) paths)
            res    (a/resolve-workspace parsed)
            got    (qs/queried-workspace res)
            added  (map query-adds res got)]
        (is (not-any? #{::changed} added) (str "the pass changed more than query blocks: " (pr-str got)))
        (when adds
          (is (matches? adds (vec (apply concat (remove #{::changed} added))))
              (str "adds, got " (pr-str (vec (apply concat (remove #{::changed} added)))))))
        (doseq [[path pat] docs]
          (let [d (some #(when (= path (q/path %)) %) got)]
            (is (matches? pat d) (str path ", got " (pr-str d)))))))))

;; --- cli case ----------------------------------------------------------------

(defn- only-form
  "The one EDN form `s` holds, or ::not-one when it holds none or more."
  [s]
  (let [r   (java.io.PushbackReader. (java.io.StringReader. s))
        eof (Object.)
        one (edn/read {:eof eof :default tagged-literal} r)]
    (if (and (not= eof one) (= eof (edn/read {:eof eof :default tagged-literal} r))) one ::not-one)))

(defn- external-command
  "The command line, as a vector, that the cli and lsp cases run in place of
  this implementation in process: the environment variable MEDL_COMMAND split
  at whitespace (`target/medl`, `bb medl`), or nil when it is unset."
  []
  (some-> (System/getenv "MEDL_COMMAND") str/trim not-empty (str/split #"\s+")))

(defn- start
  "Start `cmd` with `args` in this directory: the java.lang.Process."
  ^Process [cmd args]
  (.start (ProcessBuilder. ^java.util.List (vec (concat cmd (map str args))))))

(defn- run-external
  "Run `cmd` with `args`, `in` on standard input: [exit status, the bytes of
  standard output, standard error as a string]."
  [cmd args ^bytes in]
  (let [p   (start cmd args)
        out (future (.readAllBytes (.getInputStream p)))
        err (future (slurp (.getErrorStream p)))]
    (with-open [w (.getOutputStream p)] (.write w in))
    [(.waitFor p) @out @err]))

(defn- json-key
  "A JSON key as the server's own maps hold it: a keyword, but a uri (a key of
  a workspace edit's :changes) stays a string."
  [k]
  (if (re-find #"[:/]" k) k (keyword k)))

(defn- frame
  "LSP messages framed as the base protocol says: a Content-Length header,
  counting UTF-8 bytes, before each JSON body."
  [msgs]
  (let [o (java.io.ByteArrayOutputStream.)]
    (doseq [m msgs :let [b (.getBytes (json/generate-string m) "UTF-8")]]
      (.write o (.getBytes (str "Content-Length: " (alength b) "\r\n\r\n") "UTF-8"))
      (.write o b))
    (.toByteArray o)))

(defn- unframe
  "The LSP messages that the bytes `bs` frame, keys as keywords; ::unframed
  when they hold anything else."
  [^bytes bs]
  (let [s (String. bs "UTF-8")]
    (loop [i 0, out []]
      (if (= i (alength bs))
        out
        (let [head (re-find #"^Content-Length: (\d+)\r\n\r\n" (String. bs i (- (alength bs) i) "UTF-8"))
              n    (some-> head second parse-long)
              j    (when n (+ i (count (.getBytes ^String (first head) "UTF-8")) n))]
          (if (and j (<= j (alength bs)))
            (recur j (conj out (json/parse-string (String. bs (- j n) n "UTF-8") json-key)))
            ::unframed))))))

(defn- with-stdio
  "Call `f` with standard input holding the bytes `in`; [its result, the bytes
  it wrote to standard output]."
  [^bytes in f]
  (let [old-in System/in, old-out System/out
        o (java.io.ByteArrayOutputStream.)]
    (try (System/setIn (java.io.ByteArrayInputStream. in))
         (System/setOut (java.io.PrintStream. o true "UTF-8"))
         [(f) (.toByteArray o)]
         (finally (System/setIn old-in) (System/setOut old-out)))))

(defn- run-cli [file]
  (doseq [{:keys [name args files expect stdin]} (read-cases file)]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [dir  (.toFile (java.nio.file.Files/createTempDirectory "medl-cli" (make-array java.nio.file.attribute.FileAttribute 0)))
            ;; a string names a file or folder in `dir`; any other value is an
            ;; argument as it prints: `x.medl` (a symbol), `0`, `[2 2]`
            args (concat (take 1 args) (map #(if (string? %) (.getPath (io/file dir %)) (pr-str %)) (rest args)))
            _    (doseq [[f s] files] (let [x (io/file dir f)] (io/make-parents x) (spit x s)))
            err  (java.io.StringWriter.)
            out  (java.io.StringWriter.)
            [code bytes] (if-let [cmd (external-command)]
                           (let [[code bytes e] (run-external cmd args (frame stdin))]
                             (.write err ^String e)
                             [code bytes])
                           (with-stdio (frame stdin) #(binding [*err* err *out* out] (apply cli/run args))))
            _    (.write out (String. ^bytes bytes "UTF-8"))
            ctx  (str "stdout " (pr-str (str out)) ", stderr " (pr-str (str err)))]
        (when (contains? expect :messages)
          (let [got (unframe bytes)]
            (is (matches? (:messages expect) got) (str "messages, got " (pr-str got) "; " ctx))))
        (when (contains? expect :exit) (is (= (:exit expect) code) (str "exit; " ctx)))
        (when (contains? expect :exit-not) (is (not= (:exit-not expect) code) (str "exit; " ctx)))
        (when (contains? expect :out) (is (= (:out expect) (only-form (str out))) (str "stdout; " ctx)))
        (when (:out-empty expect) (is (str/blank? (str out)) (str "stdout empty; " ctx)))
        (when (:err-empty expect) (is (str/blank? (str err)) (str "stderr empty; " ctx)))
        (when (:err-some expect) (is (not (str/blank? (str err))) (str "stderr some; " ctx)))
        (when-let [n (:err-lines expect)]
          (is (= n (count (remove str/blank? (str/split-lines (str err))))) (str "stderr lines; " ctx)))))))

;; --- workspace case --------------------------------------------------------

(defn- run-document [dir]
  (let [got (p/normalize (p/parse (slurp (io/file dir "input.medl"))))
        exp (p/normalize (read-edn (io/file dir "expected.edn")))]
    (is (= exp got) (str "document case " (.getName dir)))))

(defn- added-marks
  "{target [child …]}: for the first reference of each target in `before`, the
  children analysis added to it in `after`."
  [before after]
  (reduce (fn [m [b r]]
            (let [t (first (filter keyword? (rest b)))]
              (if (contains? m t) m (assoc m t (vec (drop (count b) r))))))
          {} (map vector (q/blocks before :ref) (q/blocks after :ref))))

(defn- run-workspace [dir]
  (let [files (sort-by key (medl-files dir))
        parsed (for [[rel f] files] (p/parse* (slurp f)))
        docs  (mapv (fn [[rel _] {:keys [tree]}] (into [:doc [:path rel]] (rest tree))) files parsed)
        res   (a/resolve-workspace docs)
        glued (a/glued-reports docs (into {} (map (fn [[rel _] {ds :diagnostics}] [rel (filter #(= :glued (:kind %)) ds)])
                                                  files parsed)))
        by    (into {} (map (fn [d r] [(q/path d) [d r]]) docs res))
        exp   (read-edn (io/file dir "expected.edn"))]
    (doseq [[path {:keys [marks doc] :as want}] exp
            :let [[before after] (get by path)]]
      (testing (str (.getName dir) " " path)
        (is before (str "no document at " path))
        (doseq [[t m] marks]
          (is (matches? m (get (added-marks before after) t))
              (str t " → " (pr-str (get (added-marks before after) t)))))
        (when doc
          (is (matches? doc after) (str "doc, got " (pr-str after))))
        (when (contains? want :glued)
          (is (= (:glued want) (set (for [g glued :when (= path (:path g))] (:data g))))
              (str "glued, got " (pr-str glued))))))))

;; --- lsp case --------------------------------------------------------------
;;
;; {:name :satisfy
;;  :files {"x.medl" "…"}       written under a fresh root folder
;;  :outside {"o.medl" "…"}     written in a folder beside the root
;;  :init {…}                   initializationOptions
;;  :root :uri|:folders|:none   how `initialize` names the root (default :uri)
;;  :steps [step …]}
;;
;; A step is one of
;;   {:open f}  {:open f :text s}  {:change f :text s}  {:close f}
;;   {:open-untitled n :text s}                  a buffer with no file, `untitled:n`
;;   {:disk f :text s}  {:disk f :delete true}   the file changes on disk, and
;;                                               the editor says so (watched files)
;;   {:diagnostics f :expect pat}                what was last published for f
;;   {:request method :doc f :at loc :params {…} :expect pat}
;; `:at` is a position: [line character], or a needle string (its first
;; occurrence in f's text), or [needle k] (k characters into it), or
;; [needle k n] (its n-th occurrence, from 0).
;;
;; Results are seen in the corpus's terms: every uri as its file's path relative
;; to the root (`outside/f` beside it), every range as [line char line char],
;; counted from 0 as the LSP counts them; a workspace edit
;; {:changes {uri [edit …]}} as [[path text-after-the-edits] …], nil when it
;; changes nothing; a completion item's :insertText is its textEdit's or label's when it
;; gives none. A codeAction request sends, as an editor does, the diagnostics last
;; published for f whose range holds the position.
;; Checks: `:expect`, a pattern for the whole result (a set: the same elements,
;; any order; maps: the keys listed; `none`: nil or empty); `:expect-some` patterns each some element
;; matches; `:expect-none` patterns no element matches; `:includes` strings the
;; printed result holds.

(defn- tmp-dir [prefix]
  (.toFile (java.nio.file.Files/createTempDirectory prefix (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- uri-of [^java.io.File f] (str (.toUri (.toPath (.getAbsoluteFile f)))))

(defn- loc-pos
  "The position `at` names in `text`."
  [text at]
  (if (and (vector? at) (number? (first at)))
    {:line (first at) :character (second at)}
    (let [[needle k n] (if (string? at) [at 0 0] [(first at) (or (second at) 0) (or (nth at 2 nil) 0)])
          idx (loop [from 0, n n]
                (let [i (str/index-of text needle from)]
                  (assert i (str "needle " needle " not in " text))
                  (if (zero? n) i (recur (inc i) (dec n)))))
          i   (+ idx k)
          pre (subs text 0 i)]
      {:line (count (filter #{\newline} pre))
       :character (- i (inc (or (str/last-index-of pre "\n") -1)))})))

(defn- apply-edits
  "`text` after the LSP text edits, applied from the last."
  [text edits]
  (let [lines  (str/split text #"\n" -1)
        offset (fn [{:keys [line character]}]
                 (+ (reduce + (map #(inc (count %)) (take line lines))) character))]
    (reduce (fn [t {:keys [range newText]}]
              (str (subs t 0 (offset (:start range))) newText (subs t (offset (:end range)))))
            text
            (sort-by (comp (juxt :line :character) :start :range) #(compare %2 %1) edits))))

(defn- lsp-range? [x] (and (map? x) (= #{:start :end} (set (keys x))) (map? (:start x))))

(defn- seen
  "A server result in the corpus's terms (see above)."
  [x rel text-of]
  (cond
    (lsp-range? x) [(-> x :start :line) (-> x :start :character) (-> x :end :line) (-> x :end :character)]
    (and (map? x) (map? (:changes x)) (= 1 (count x)))
    (not-empty (vec (for [[u es] (:changes x) :when (seq es)]
                      [(rel (name u)) (apply-edits (text-of (rel (name u))) es)])))
    (map? x) (let [m (into {} (for [[k v] x] [k (if (= :uri k) (rel v) (seen v rel text-of))]))]
               (if (and (contains? m :label) (not (contains? m :insertText)))
                 (assoc m :insertText (or (get-in x [:textEdit :newText]) (:label x)))
                 m))
    (sequential? x) (mapv #(seen % rel text-of) x)
    :else x))

(defn- lsp-matches?
  "`matches?`, with maps matched on the keys the pattern lists and a set
  pattern matching a sequence of the same elements in any order."
  [pat v]
  (cond
    (= '_ pat) true
    (= 'none pat) (or (nil? v) (and (coll? v) (empty? v)))
    (set? pat) (and (sequential? v) (= (count pat) (count v))
                    (loop [ps (seq pat), vs v]
                      (if-let [p (first ps)]
                        (when-let [i (first (keep-indexed (fn [i x] (when (lsp-matches? p x) i)) vs))]
                          (recur (rest ps) (into (subvec (vec vs) 0 i) (subvec (vec vs) (inc i)))))
                        true)))
    (and (map? pat) (map? v)) (every? (fn [[k pv]] (and (contains? v k) (lsp-matches? pv (get v k)))) pat)
    (and (vector? pat) (sequential? v)) (and (= (count pat) (count v)) (every? true? (map lsp-matches? pat v)))
    :else (= pat v)))

(defn- check-result [{:keys [expect expect-some expect-none includes] :as step} got]
  (when (contains? step :expect)
    (is (lsp-matches? expect got) (str "expect " (pr-str expect) ", got " (pr-str got))))
  (doseq [p expect-some]
    (is (some #(lsp-matches? p %) got) (str "some element matches " (pr-str p) ", got " (pr-str got))))
  (doseq [p expect-none]
    (is (not-any? #(lsp-matches? p %) got) (str "no element matches " (pr-str p) ", got " (pr-str got))))
  (doseq [s includes]
    (is (str/includes? (pr-str got) s) (str "result includes " s ", got " (pr-str got)))))

(defn- read-frame
  "The next LSP message framed on `in`, keys as keywords; nil at its end."
  [^java.io.InputStream in]
  (let [line (fn [] (loop [sb (StringBuilder.)]
                      (let [c (.read in)]
                        (cond (= c -1) nil
                              (= c 10) (str/trimr (str sb))
                              :else (recur (.append sb (char c)))))))]
    (loop [n nil]
      (when-let [l (line)]
        (if (str/blank? l)
          (let [buf (.readNBytes in (int n))] (json/parse-string (String. buf "UTF-8") json-key))
          (recur (if-let [[_ k] (re-find #"(?i)^content-length:\s*(\d+)" l)] (parse-long k) n)))))))

(defn- in-process-server
  "A server in this process: {:send f :stop f}, `f` taking a message and giving
  the messages the server writes for it."
  []
  (let [state (atom {:docs {}})]
    {:send (fn [msg] (let [[st outs] (lsp/process @state msg)] (reset! state st) (remove nil? outs)))
     :stop (fn [])}))

(defn- external-server
  "A server run as `cmd lsp`: {:send f :stop f} as `in-process-server`. After a
  notification, a request of a method no requirement names marks where its
  messages end: the server answers every request, in order."
  [cmd]
  (let [p   (start cmd ["lsp"])
        w   (.getOutputStream p)
        r   (.getInputStream p)
        ids (atom 0)
        put (fn [m] (.write w ^bytes (frame [(assoc m :jsonrpc "2.0")])) (.flush w))
        upto (fn [id] (loop [acc []]
                        (let [m (read-frame r)]
                          (cond (nil? m) acc
                                (and (= id (:id m)) (not (contains? m :method))) (conj acc m)
                                :else (recur (conj acc m))))))]
    {:send (fn [msg]
             (put msg)
             (if (contains? msg :id)
               (upto (:id msg))
               (let [id (str "sync-" (swap! ids inc))]
                 (put {:id id :method "medl-corpus/sync"})
                 (vec (butlast (upto id))))))
     :stop (fn []
             (put {:id "stop" :method "shutdown"})
             (upto "stop")
             (put {:method "exit"})
             (.close w)
             (is (zero? (.waitFor p)) "the server exits with status 0 after shutdown and exit"))}))

(defn- run-lsp [file]
  (doseq [{:keys [name files outside init root steps capabilities triggers]} (read-cases file)]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [base  (tmp-dir "medl-lsp")
            dir   (doto (io/file base "root") .mkdirs)
            odir  (doto (io/file base "outside") .mkdirs)
            fileof (fn [f] (if (str/starts-with? f "outside/") (io/file odir (subs f 8)) (io/file dir f)))
            uri   (fn [f] (if (str/starts-with? f "untitled:") f (uri-of (fileof f))))
            slash (fn [x] (str/replace (str x) "\\" "/"))   ; Windows paths use \
            rel   (fn [u] (if (str/starts-with? u "untitled:") u (let [p (slash (.toPath (java.io.File. (java.net.URI. u))))
                                                                     d (slash (.toPath dir)), o (slash (.toPath odir))]
                            (cond (str/starts-with? p (str d "/")) (subs p (inc (count d)))
                                  (str/starts-with? p (str o "/")) (str "outside/" (subs p (inc (count o))))
                                  :else u))))
            _     (doseq [[f t] files] (let [x (io/file dir f)] (io/make-parents x) (spit x t)))
            _     (doseq [[f t] outside] (let [x (io/file odir f)] (io/make-parents x) (spit x t)))
            server (if-let [cmd (external-command)] (external-server cmd) (in-process-server))
            open  (atom {})                    ; path -> editor text
            diags (atom {})                    ; path -> last published
            text-of (fn [f] (or (get @open f) (let [x (fileof f)] (when (.exists x) (slurp x)))))
            send! (fn [msg]
                    (let [outs ((:send server) msg)]
                      (doseq [o outs :when (= "textDocument/publishDiagnostics" (:method o))]
                        (swap! diags assoc (rel (get-in o [:params :uri])) (get-in o [:params :diagnostics])))
                      (some #(when (and (contains? % :id) (= (:id msg) (:id %))) (:result %)) outs)))
            ids   (atom 0)]
        (let [answer (send! {:id (swap! ids inc) :method "initialize"
                             :params (cond-> {:initializationOptions (or init {})}
                                       (contains? #{nil :uri} root) (assoc :rootUri (uri-of dir))
                                       (= :folders root)  (assoc :workspaceFolders [{:uri (uri-of dir) :name "root"}]))})
              caps   (:capabilities answer)
              sync   (:textDocumentSync caps)]
          ;; :capabilities, the exact set of capabilities `initialize` advertises;
          ;; the document sync among them covers opening, changing and closing
          (when capabilities
            (is (= capabilities (set (keep (fn [[k v]] (when v k)) caps)))
                (str "capabilities, got " (pr-str caps)))
            (when (contains? capabilities :textDocumentSync)
              (is (and (:openClose sync) (pos? (or (:change sync) 0)))
                  (str "document sync of open, change and close, got " (pr-str sync)))))
          ;; :triggers, characters `initialize` advertises as asking for completion
          (when triggers
            (is (every? (set (:triggerCharacters (:completionProvider caps))) triggers)
                (str "completion triggers, got " (pr-str (:completionProvider caps))))))
        (send! {:method "initialized" :params {}})
        (doseq [{:keys [request doc at params diagnostics disk] :as step} steps]
          (cond
            (:open-untitled step)
            (let [f (str "untitled:" (:open-untitled step)), t (:text step)]
              (swap! open assoc f t)
              (send! {:method "textDocument/didOpen"
                      :params {:textDocument {:uri f :languageId "medl" :version 1 :text t}}}))
            (:open step)
            (let [f (:open step), t (or (:text step) (text-of f))]
              (swap! open assoc f t)
              (send! {:method "textDocument/didOpen"
                      :params {:textDocument {:uri (uri f) :languageId "medl" :version 1 :text t}}}))
            (:change step)
            (let [f (:change step)]
              (swap! open assoc f (:text step))
              (send! {:method "textDocument/didChange"
                      :params {:textDocument {:uri (uri f) :version 2} :contentChanges [{:text (:text step)}]}}))
            (:close step)
            (let [f (:close step)]
              (swap! open dissoc f)
              (send! {:method "textDocument/didClose" :params {:textDocument {:uri (uri f)}}}))
            disk
            (let [x (fileof disk), existed (.exists x)]
              (if (:delete step) (.delete x) (do (io/make-parents x) (spit x (:text step))))
              (send! {:method "workspace/didChangeWatchedFiles"
                      :params {:changes [{:uri (uri disk) :type (cond (:delete step) 3 existed 2 :else 1)}]}}))
            diagnostics
            (check-result step (seen (get @diags diagnostics) rel text-of))
            request
            (let [pos (when at (loc-pos (text-of doc) at))
                  ps  (cond-> (merge {:textDocument {:uri (uri doc)}} params)
                        pos (assoc :position pos)
                        (= "textDocument/codeAction" request)
                        (assoc :range {:start pos :end pos}
                               :context {:diagnostics (vec (filter (fn [{:keys [range]}]
                                                                     (and (<= (compare [(-> range :start :line) (-> range :start :character)]
                                                                                       [(:line pos) (:character pos)]) 0)
                                                                          (<= (compare [(:line pos) (:character pos)]
                                                                                       [(-> range :end :line) (-> range :end :character)]) 0)))
                                                                   (get @diags doc)))}))]
              (check-result step (seen (send! {:id (swap! ids inc) :method request :params ps}) rel text-of)))))
        ((:stop server))))))

;; --- workflow cases --------------------------------------------------------

(defn- expand-fps
  "Replace `{{fp:key}}` (against `spec`) and `{{fp-before:key}}` (against
  `spec-before`) placeholders in `docs` ({doc source}) with the fingerprint of
  that block."
  ([spec docs] (expand-fps spec nil docs))
  ([spec spec-before docs]
   (if (empty? docs)
     {}
     (let [mk-map (fn [s]
                    (when (seq s)
                      (let [info (wf/spec-info s)]
                        (into {} (concat
                                  (for [[_ {:keys [key fingerprint]}] info]
                                    [(if (namespace key) (str (namespace key) "/" (name key)) (name key)) fingerprint])
                                  (for [[ep {:keys [fingerprint]}] info]
                                    [(pr-str ep) fingerprint]))))))
           by-k   (mk-map spec)
           by-b   (mk-map (or spec-before spec))]
       (into {} (for [[d src] docs]
                  [d (-> src
                         (str/replace #"\{\{fp:([^}]+)\}\}"
                                      (fn [[_ k]] (or (get by-k k)
                                                      (throw (ex-info (str "unknown fingerprint placeholder: " k) {:known (keys by-k)})))))
                         (str/replace #"\{\{fp-before:([^}]+)\}\}"
                                      (fn [[_ k]] (or (get by-b k)
                                                      (throw (ex-info (str "unknown before fingerprint placeholder: " k) {:known (keys by-b)}))))))]))))))

(defn- run-fingerprint [file]
  (doseq [{:keys [name a b block same canonical sha256-format]} (:cases (read-cases file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [pick (fn [src]
                   (let [t (into [:doc [:path "spec/a.medl"]] (rest (p/parse src)))]
                     (if block
                       (first (filter #(= block (q/id %)) (q/blocks t)))
                       t)))
            ba (pick a)
            fa (wf/fingerprint ba)]
        (when sha256-format
          (is (re-matches #"^sha256:[0-9a-f]{64}$" fa) (str "sha256 format, got " fa)))
        (when canonical
          (is (= canonical (wf/canonical-edn (wf/normalize-block ba)))
              (str "canonical EDN for " name)))
        (when (some? b)
          (let [fb (wf/fingerprint (pick b))]
            (if same
              (is (= fa fb) (str "expected equal fingerprints for " name))
              (is (not= fa fb) (str "expected different fingerprints for " name)))))))))

(defn- run-commits [file]
  (let [{:keys [config reqs cases]} (read-cases file)]
    (doseq [{:keys [name message files spec spec-before
                    index-before index-after
                    inspections-before inspections-after
                    state-before state-after
                    escalations-before escalations-after expect] :as c} cases]
      (testing (str (.. file getParentFile getName) "/" name)
        (let [sb  (when state-before (expand-fps (or spec-before spec) spec-before state-before))
              sa  (when state-after (expand-fps spec spec-before state-after))
              ib  (when inspections-before (expand-fps (or spec-before spec) spec-before inspections-before))
              ia  (when inspections-after (expand-fps spec spec-before inspections-after))
              got (set (map :req (wf/check {:message message
                                            :files files
                                            :reqs reqs
                                            :spec spec
                                            :index-before index-before
                                            :index-after index-after
                                            :inspections-before ib
                                            :inspections-after ia
                                            :state-before sb
                                            :state-after sa
                                            :escalations-before escalations-before
                                            :escalations-after escalations-after
                                            :merge? (boolean (:merge c))}
                                           (merge config (:config c)))))]
          (is (= expect got) (str "commit case " name ", got " (pr-str got))))))))

(defn- run-trace [file]
  (doseq [{:keys [name spec index inspections state escalations external-spec complete expect holds]} (:cases (read-cases file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [insps (expand-fps spec (or inspections {}))
            st    (expand-fps spec (or state {}))
            escs  (or escalations {})
            g     (wf/graph spec index insps wf/default-index-path escs)
            vs    (if complete
                    (wf/complete-check {:spec spec :index index :inspections insps
                                        :state st :escalations escs :external-spec external-spec})
                    (wf/trace g (wf/spec-info spec) st external-spec))
            got   (set (map (juxt :req #(or (:id %) (:where %))) vs))]
        (is (= expect got) (str "trace case " name ", got " (pr-str got)))
        (when holds
          (is (matches? holds (vec g)) (str "graph documents, got " (pr-str g))))))))

(defn- run-open [file]
  (doseq [{:keys [name stamp-from spec state escalations external-spec expect]} (:cases (read-cases file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [st  (if stamp-from
                  (wf/stamp-docs stamp-from external-spec)
                  (expand-fps spec (or state {})))
            got (set (map (fn [{:keys [endpoint status via-endpoint]}]
                            (if via-endpoint [endpoint status via-endpoint] [endpoint status]))
                          (wf/open-reqs spec st (or escalations {}) external-spec)))]
        (is (= expect got) (str "open case " name ", got " (pr-str got)))))))

(defn- run-lint [file]
  (doseq [{:keys [name spec expect]} (:cases (read-cases file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [got (set (map (juxt :req :where :severity) (wf/spec-lint spec)))]
        (is (= expect got) (str "lint case " name))))))

(defn- run-indexer [file]
  (doseq [{:keys [name areas files expect]} (:cases (read-cases file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory "medl-index" (make-array java.nio.file.attribute.FileAttribute 0)))]
        (doseq [[path text] files]
          (let [f (io/file dir path)] (io/make-parents f) (spit f text)))
        (let [doc (p/parse (wf/index-text (wf/corpus-tests (.getPath dir) areas)))
              got (set (for [t (q/blocks doc :test)]
                         [(q/id t) (vec (for [s (q/child-blocks t) :when (= :satisfy (q/tag s))
                                              r (q/child-blocks s) :when (= :ref (q/tag r))]
                                          (second r)))]))]
          (is (= expect got) (str "indexer case " name)))))))

(defn- run-report [file]
  (doseq [{:keys [name tool commits files message expect]} (:cases (read-cases file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory "medl-report" (make-array java.nio.file.attribute.FileAttribute 0)))
            msg (io/file (io/file dir ".git") "medl-msg")
            put (fn [fs] (doseq [[path text] fs]
                           (let [f (io/file dir path)] (io/make-parents f) (spit f text))))]
        (sh/with-sh-dir (.getPath dir)
          (sh/sh "git" "init" "-q")
          (sh/sh "git" "config" "user.email" "t@example.org")
          (sh/sh "git" "config" "user.name" "t")
          (doseq [c commits]
            (put (:files c))
            (sh/sh "git" "add" "-A" "--" ".")
            (sh/sh "git" "commit" "-q" "--no-verify" "-m" (:message c)))
          (put files)
          (sh/sh "git" "add" "--" ".")
          (spit msg (str message))
          (let [out  (java.io.StringWriter.)
                code (binding [*out* out *err* out]
                       (case tool
                         "trace"          (wf/trace-cmd)
                         "impl-test"      (wf/impl-test-cmd)
                         "check-complete" (wf/check-complete-cmd)
                         "check-commit"   (wf/check-commit (.getPath msg))
                         "check-change"   (wf/check-change-cmd "--base" "HEAD~1" "--head" "HEAD" "--message-file" (.getPath msg))))
                lines (str/split-lines (str out))]
            (when (contains? expect :exit)
              (is (= (:exit expect) code) (str "exit code; printed " out)))
            (doseq [needles (:lines expect)]
              (is (some (fn [l] (every? #(str/includes? l %) needles)) lines)
                  (str "a line holds " needles ", printed " out)))))))))

;; --- highlighting (@highlight) ----------------------------------------------
;;
;; Every grammar the project ships for an editor is a @highlight/highlighter,
;; checked by the same cases. Each maps its own scopes to the classes in a
;; classes.json beside it: a scope, or a prefix of it at a dot, to a class name,
;; or to null for "no class". A character takes the class of its innermost
;; mapped scope (TextMate) or of the smallest capture holding it (tree-sitter).

(def ^:private highlighters
  [{:name "tree-sitter" :dir "tree-sitter-medl"
    :classes "tree-sitter-medl/queries/classes.json"}
   {:name "textmate" :grammar "editors/vscode/syntaxes/medl.tmLanguage.json"
    :classes "editors/vscode/syntaxes/classes.json"}])

(defn- json-str [x] (json/generate-string x))
(defn- read-json [s] (json/parse-string s))

(defn- scope-class
  "The class `classes` gives `scope`: [found? class], by its longest prefix at a
  dot that `classes` names."
  [classes scope]
  (let [parts (str/split scope #"\.")]
    (some (fn [k] (let [p (str/join "." (take k parts))]
                    (when (contains? classes p) [true (get classes p)])))
          (range (count parts) 0 -1))))

(defn- line-starts [^String text]
  (vec (cons 0 (keep-indexed (fn [i c] (when (= c \newline) (inc i))) text))))

(defn- ts-captures
  "tree-sitter's captures of each text, [[start end name] …], start and end
  offsets into the text."
  [texts]
  (let [dir   (tmp-dir "medl-ts")
        files (vec (map-indexed (fn [i t] (doto (io/file dir (str "h" i ".medl")) (spit t))) texts))
        {:keys [exit out err]} (apply sh/sh "tree-sitter" "query" "-p" "tree-sitter-medl"
                                      "tree-sitter-medl/queries/highlights.scm" "--captures"
                                      (map #(.getPath %) files))
        _     (when-not (zero? exit) (throw (ex-info (str "tree-sitter query failed: " err out) {})))
        index (into {} (map-indexed (fn [i f] [(.getPath f) i]) files))
        caps  (loop [ls (str/split-lines out), cur nil, acc {}]
                (if-let [l (first ls)]
                  (if-let [i (index (str/trim l))]
                    (recur (rest ls) i acc)
                    (if-let [[_ nm r1 c1 r2 c2] (re-find #"capture: \d+ - ([^,]+), start: \((\d+), (\d+)\), end: \((\d+), (\d+)\)" l)]
                      (recur (rest ls) cur (update acc cur (fnil conj []) [nm (mapv parse-long [r1 c1 r2 c2])]))
                      (recur (rest ls) cur acc)))
                  acc))]
    (vec (for [i (range (count texts))
               :let [text (nth texts i), starts (line-starts text)
                     lines (str/split text #"\n" -1)
                     ;; tree-sitter counts columns in bytes
                     at (fn [r c] (let [l (nth lines r "")
                                        bs (.getBytes ^String l "UTF-8")]
                                    (+ (nth starts r (count text))
                                       (count (String. bs 0 (int (min c (alength bs))) "UTF-8")))))]]
           (vec (for [[nm [r1 c1 r2 c2]] (get caps i)] [(at r1 c1) (at r2 c2) nm]))))))

(defn- tm-tokens
  "The TextMate grammar's tokens of each text, [[start end [scope …]] …]."
  [grammar texts]
  (let [{:keys [exit out err]} (sh/sh "node" "test/medl/highlight/textmate.mjs"
                                      :in (json-str {"grammar" grammar "texts" texts}))]
    (when-not (zero? exit) (throw (ex-info (str "textmate tokenizer failed: " err) {})))
    (read-json out)))

(defn- char-classes
  "The class of each character of `text` by highlighter `h`: a vector, nil
  where it has none."
  [h text tokens]
  (let [classes (read-json (slurp (:classes h)))
        n       (count text)]
    (if (:grammar h)
      (let [v (object-array n)]
        (doseq [[s e scopes] tokens, i (range s e)]
          (aset v i (some-> (some #(scope-class classes %) (reverse scopes)) second)))
        (vec v))
      (vec (for [i (range n)]
             (let [holding (->> tokens
                                (map-indexed vector)
                                (filter (fn [[_ [s e nm]]] (and (<= s i) (< i e) (scope-class classes nm)))))
                   [_ [_ _ nm]] (when (seq holding)
                                  (reduce (fn [[ja [sa ea] :as a] [jb [sb eb] :as b]]
                                            (if (or (< (- eb sb) (- ea sa)) (and (= (- eb sb) (- ea sa)) (> jb ja))) b a))
                                          holding))]
               (when nm (second (scope-class classes nm)))))))))

(defn- spans
  "The runs of `text` that take one class, as [[class text] …]: spaces, tabs
  and line breaks take no part, nor do the characters of `ignore`, so they
  neither end a run nor start one; any other character with no class ends it."
  [text cls ignore]
  (let [skip (set (for [needle ignore
                        :let [k (str/index-of text needle)] :when k
                        i (range k (+ k (count needle)))] i))]
    (loop [i 0, cur nil, out []]
      (let [close #(if cur (conj % [(keyword (:c cur)) (subs text (:s cur) (inc (:e cur)))]) %)]
        (if (>= i (count text))
          (close out)
          (let [ch (.charAt ^String text i), c (nth cls i)]
            (cond
              (or (#{\space \tab \newline \return} ch) (skip i)) (recur (inc i) cur out)
              (nil? c)                    (recur (inc i) nil (close out))
              (and cur (= c (:c cur)))    (recur (inc i) (assoc cur :e i) out)
              :else                       (recur (inc i) {:c c :s i :e i} (close out)))))))))

(defn- run-highlight [file]
  (when-let [cases (not-empty (read-cases file))]
   (let [cases cases
        texts (mapv :input cases)]
    (doseq [{:keys [name input satisfy]} cases
            :when (some #{:highlight/highlight-class} satisfy)
            :let [{:keys [diagnostics unclosed]} (p/parse* input)]]
      (testing (str (.. file getParentFile getName) "/" name)
        (is (and (not-any? #(= :error (:severity %)) diagnostics) (empty? unclosed))
            "a highlight-class case is well-formed text (@highlight/well-formed)")))
    (doseq [h highlighters
            :let [toks (if (:grammar h) (tm-tokens (:grammar h) texts) (ts-captures texts))]]
      (doseq [[{:keys [name input ignore] :as c} tokens] (map vector cases toks)]
        (testing (str (.. file getParentFile getName) "/" name " (" (:name h) ")")
          (let [got (spans input (char-classes h input tokens) ignore)]
            (is (= (:spans c) got) (str (:name h) ": expect " (pr-str (:spans c)) ", got " (pr-str got))))))))))

;; --- discovery -------------------------------------------------------------

(defn- case-dirs [] (filter #(.isDirectory %) (.listFiles root)))

(defn- run-corpus
  "Run every case directory, each through the runner of its shape; a directory
  case runs when its satisfy.edn names `*component*`."
  []
  (when (.isDirectory root)
    (doseq [dir (sort-by #(.getName %) (case-dirs))]
      (let [files (into #{} (map #(.getName %)) (.listFiles dir))
            dir-case? (fn [] (for-component? (read-edn (io/file dir "satisfy.edn"))))]
        (cond
          (contains? files "cases.edn")     (run-cases (io/file dir "cases.edn"))
          (contains? files "query.edn")     (run-query (io/file dir "query.edn"))
          (contains? files "lsp.edn")       (run-lsp (io/file dir "lsp.edn"))
          (contains? files "cli.edn")       (run-cli (io/file dir "cli.edn"))
          (contains? files "highlight.edn") (run-highlight (io/file dir "highlight.edn"))
          (contains? files "commits.edn")     (run-commits (io/file dir "commits.edn"))
          (contains? files "trace.edn")       (run-trace (io/file dir "trace.edn"))
          (contains? files "open.edn")        (run-open (io/file dir "open.edn"))
          (contains? files "fingerprint.edn") (run-fingerprint (io/file dir "fingerprint.edn"))
          (contains? files "lint.edn")        (run-lint (io/file dir "lint.edn"))
          (contains? files "indexer.edn")   (run-indexer (io/file dir "indexer.edn"))
          (contains? files "report.edn")    (run-report (io/file dir "report.edn"))
          (and (contains? files "input.medl")
               (contains? files "expected.edn")) (when (dir-case?) (run-document dir))
          (contains? files "expected.edn")  (when (dir-case?) (run-workspace dir))
          :else (is false (str "corpus case " (.getName dir) " has no recognised shape")))))))

(defn- components
  "The components of the specification: the documents of spec/."
  []
  (sort (for [f (.listFiles (io/file "spec"))
              :let [n (.getName f)]
              :when (str/ends-with? n ".medl")]
          (subs n 0 (- (count n) 5)))))

(defn- run-component
  "Run the cases of component `c`, and print how many assertions they made."
  [c]
  (let [before @t/*report-counters*]
    (binding [*component* c] (run-corpus))
    (let [after @t/*report-counters*
          d (fn [k] (- (get after k 0) (get before k 0)))]
      (println (str c ": " (d :pass) " passed, " (d :fail) " failed, " (d :error) " errors")))))

(defmacro ^:private defcomponent-tests
  "One deftest per component, conformance-<doc>."
  []
  `(do ~@(for [c (components)]
           `(deftest ~(symbol (str "conformance-" c)) (run-component ~c)))))

(defcomponent-tests)
