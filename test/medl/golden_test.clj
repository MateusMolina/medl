;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.golden-test
  "Runner for the conformance corpus under `test/golden/` (@workflow/test). The
  corpus is plain data, independent of this implementation; this namespace is
  the one adapter between the two. Case shapes, discovered by the files a case
  directory contains:

    input.medl + expected.edn   a *document* case: (= (parse input) expected)
    cases.edn                   a *parse* vector: per case, parse :input, then
                                :expect    the first block of its tag matches
                                :doc       the whole tree matches
                                :contains  some block of the tree matches
                                :holds     the tree satisfies those @tree requirements
                                :edges     the tree's relation graph (@query/edge), [from to type]
                                :diagnostics     a diagnostic at each {:line :col}
                                :no-diagnostics  no diagnostic at all
                                :glued     exactly these glued names reported,
                                           [{:line :col :name} …]
    render.edn                  a *render* vector: per case, the tree a backend
                                emits (@render/pass-order) for :input and :opts;
                                :expect is {tag [attrs …]} — the listed attribute
                                keys of every block of that tag, in order — or
                                :expect-kids, patterns for the tree's children
    *.medl + expected.edn       a *workspace* case: build the index over every
                                doc, assert each \"doc/ref\" resolution (subset):
                                {:status :ok|:ambiguous|:unresolved :target
                                 :candidates [file …]}; a doc's `:glued` key,
                                the set of glued names analysis reports for it
    cli.edn                     a *cli* vector: per case, run `medl` on :args,
                                each after the first a path in a fresh directory
                                holding :files; compare :exit/:exit-not, the one
                                EDN form stdout holds (:out), and which stream
                                is empty (:out-empty, :err-empty) or not (:err-some)
    lsp.edn                     an *lsp* vector: per case, a server started on
                                a fresh root folder holding :files, driven by
                                :steps of LSP messages (see `run-lsp`)
    commits.edn, trace.edn,     the workflow's vectors (@workflow): commit checks,
    open.edn, withdraw.edn,     traceability, open requirements (with the message
    lint.edn, indexer.edn       of the last deflate, :last-deflate), stale
                                inspections, a requirement's text, and the
                                corpus indexer over :files written to a fresh
                                directory
    report.edn                  a workflow *tool* run in a fresh git repository
                                holding :files: `trace`, or `check-commit` on
                                :message with every file staged; compare :exit,
                                and for each needle vector of :lines, some line
                                it prints holds them all

  In a pattern, `_` matches any value. Positions in the corpus are 1-based, as
  an editor shows them; this parser reports them 0-based. The handled language
  `:medl-test` (@render/handler) is the corpus's own: its handler gives
  `[:handled source]`."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.java.shell :as sh]
            [medl.parser :as p]
            [medl.query :as q]
            [medl.analyze :as a]
            [medl.render :as r]
            [medl.handlers :as h]
            [medl.lsp :as lsp]
            [medl.workflow :as wf]
            [medl.cli :as cli]))

(def ^:private root (io/file "test" "golden"))

(defn- read-edn [f] (edn/read-string {:default tagged-literal} (slurp f)))

(defn- medl-files
  "Every `.medl` file under `dir`, recursively, as {relative-path File}."
  [dir]
  (into {}
        (for [f (file-seq dir)
              :when (and (.isFile f) (str/ends-with? (.getName f) ".medl"))]
          [(-> (.relativize (.toPath dir) (.toPath f)) str (str/replace "\\" "/")) f])))

;; --- patterns ----------------------------------------------------------------

(defn- block? [x] (and (vector? x) (keyword? (first x))))
(defn- attrs [b] (if (map? (second b)) (second b) {}))
(defn- kids [b] (if (map? (second b)) (drop 2 b) (rest b)))

(defn- matches?
  "Does `v` match pattern `pat`? `_` matches anything; a block matches when its
  tag, attribute map and children match — the attribute map exactly, or with
  `subset?` on the keys the pattern lists."
  ([pat v] (matches? pat v false))
  ([pat v subset?]
   (cond
     (= '_ pat) true
     (and (block? pat) (block? v))
     (and (= (first pat) (first v))
          (or (= '_ (second pat)) (matches? (attrs pat) (attrs v) subset?))
          (let [pk (if (= '_ (second pat)) (drop 2 pat) (kids pat)), vk (kids v)]
            (and (= (count pk) (count vk)) (every? true? (map #(matches? %1 %2 subset?) pk vk)))))
     (and (map? pat) (map? v))
     (and (if subset? true (= (set (keys pat)) (set (keys v))))
          (every? (fn [[k pv]] (and (contains? v k) (matches? pv (get v k) subset?))) pat))
     (and (vector? pat) (vector? v))
     (and (= (count pat) (count v)) (every? true? (map #(matches? %1 %2 subset?) pat v)))
     :else (= pat v))))

(defn- all-blocks [tree] (q/blocks tree (constantly true)))

;; --- the @tree requirements, as checks on a tree -----------------------------

(defn- maps-second? [tree]
  (every? (fn [b] (not-any? map? (rest (rest b)))) (all-blocks tree)))

(defn- read-back [tree] (edn/read-string {:default tagged-literal} (pr-str tree)))

(def ^:private tree-checks
  {:tree/tree-root    (fn [t] (and (block? t) (= :doc (first t))))
   :tree/block-map    maps-second?
   :tree/id-keyword   (fn [t] (every? (fn [b] (let [id (:id (attrs b))]
                                                (or (nil? id) (and (keyword? id) (nil? (namespace id))))))
                                      (all-blocks t)))
   :tree/id-unique    (fn [t] (let [ids (keep (comp :id attrs) (all-blocks t))] (= (count ids) (count (set ids)))))
   :tree/doc-identity (fn [t] (not (contains? (attrs t) :id)))
   :tree/ref-shape    (fn [t] (every? (fn [b] (some keyword? (kids b))) (q/blocks t #(= :ref (first %)))))
   :tree/head-one     (fn [t] (every? (fn [b] (>= 1 (count (filter #(and (block? %) (= :h (first %))) (kids b)))))
                                      (all-blocks t)))
   :tree/tree-plain   (fn [t] (let [t' (read-back t)]
                                (and (= t t')
                                     (= (r/prepare t {:eval? false}) (r/prepare t' {:eval? false})))))})

;; --- parse case ----------------------------------------------------------------

(defn- diag-matches? [want {:keys [line col]}]
  (and (or (nil? (:line want)) (= (:line want) (inc line)))
       (or (nil? (:col want)) (= (:col want) (inc col)))))

(defn- run-cases [file]
  (doseq [{:keys [name input expect doc contains holds edges diagnostics no-diagnostics] :as c} (read-edn file)]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [{:keys [tree glued] ds :diagnostics} (p/parse* input)
            tree (p/normalize tree)]
        (when expect
          (is (matches? (p/normalize expect) (first (q/blocks tree (first expect))))
              (str "expect, got " (pr-str (first (q/blocks tree (first expect)))))))
        (when doc
          (is (matches? (p/normalize doc) tree) (str "doc, got " (pr-str tree))))
        (when contains
          (is (some #(matches? (p/normalize contains) %) (all-blocks tree))
              (str "contains, got " (pr-str tree))))
        (doseq [req holds]
          (is ((or (tree-checks req) (constantly false)) tree) (str req " fails on " (pr-str tree))))
        (when (contains? c :edges)
          (is (= edges (set (map (juxt :from :to :type) (q/edges tree)))) (str "edges of " (pr-str tree))))
        (doseq [want diagnostics]
          (is (some #(diag-matches? want %) ds) (str "diagnostic " want ", got " (pr-str ds))))
        (when no-diagnostics
          (is (empty? ds) (str "no diagnostic, got " (pr-str ds))))
        (when (contains? c :glued)
          (is (= (set (:glued c)) (set (map (fn [g] (-> g (update :line inc) (update :col inc))) glued)))
              (str "glued, got " (pr-str glued))))))))

;; --- render case -----------------------------------------------------------

(defmethod h/handle :medl-test [block] [:handled (apply str (q/children block))])

(defn- run-render [file]
  (doseq [{:keys [name input opts expect expect-kids]} (read-edn file)]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [tree (r/prepare (if (string? input) (p/parse input) input) (merge {:eval? true} opts))]
        (doseq [[tag want] expect]
          (let [got (for [[b w] (map vector (q/blocks tree tag) want)]
                      (into {} (for [k (keys w)] [k (get (attrs b) k)])))]
            (is (and (= (count want) (count (q/blocks tree tag))) (= want (vec got)))
                (str "blocks " tag ", got " (pr-str (q/blocks tree tag))))))
        (when expect-kids
          (is (matches? (vec expect-kids) (vec (kids tree)) true)
              (str "children, got " (pr-str (vec (kids tree))))))))))

;; --- cli case ----------------------------------------------------------------

(defn- only-form
  "The one EDN form `s` holds, or ::not-one when it holds none or more."
  [s]
  (let [r   (java.io.PushbackReader. (java.io.StringReader. s))
        eof (Object.)
        one (edn/read {:eof eof :default tagged-literal} r)]
    (if (and (not= eof one) (= eof (edn/read {:eof eof :default tagged-literal} r))) one ::not-one)))

(defn- run-cli [file]
  (doseq [{:keys [name args files expect]} (read-edn file)]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [dir  (.toFile (java.nio.file.Files/createTempDirectory "medl-cli" (make-array java.nio.file.attribute.FileAttribute 0)))
            args (concat (take 1 args) (map #(.getPath (io/file dir %)) (rest args)))
            _    (doseq [[f s] files] (spit (io/file dir f) s))
            err  (java.io.StringWriter.)
            out  (java.io.StringWriter.)
            code (binding [*err* err *out* out] (apply cli/run args))
            ctx  (str "stdout " (pr-str (str out)) ", stderr " (pr-str (str err)))]
        (when (contains? expect :exit) (is (= (:exit expect) code) (str "exit; " ctx)))
        (when (contains? expect :exit-not) (is (not= (:exit-not expect) code) (str "exit; " ctx)))
        (when (contains? expect :out) (is (= (:out expect) (only-form (str out))) (str "stdout; " ctx)))
        (when (:out-empty expect) (is (str/blank? (str out)) (str "stdout empty; " ctx)))
        (when (:err-empty expect) (is (str/blank? (str err)) (str "stderr empty; " ctx)))
        (when (:err-some expect) (is (not (str/blank? (str err))) (str "stderr some; " ctx)))))))

;; --- workspace case --------------------------------------------------------

(defn- run-document [dir]
  (let [got (p/normalize (p/parse (slurp (io/file dir "input.medl"))))
        exp (p/normalize (read-edn (io/file dir "expected.edn")))]
    (is (= exp got) (str "document case " (.getName dir)))))

(defn- build-workspace
  "{basename -> [{:uri :index}]} over every `.medl` under `dir`."
  [dir]
  (reduce (fn [ws [rel f]]
            (let [idx (a/index rel (slurp f))]
              (update ws (:basename idx) (fnil conj []) {:uri rel :index idx})))
          {} (medl-files dir)))

(defn- resolution
  "This analyzer's answer in the corpus's terms (@analysis): `:status` is :ok,
  :ambiguous or :unresolved; `:target` the target it resolved to; `:candidates`
  the files of an ambiguous target's candidates, sorted."
  [{:keys [status target locations]}]
  (cond-> {:status (if (#{:error :missing-doc} status) :unresolved status)}
    (= :ok status)        (assoc :target target)
    (= :ambiguous status) (assoc :candidates (vec (sort (distinct (map :uri locations)))))))

(defn- run-workspace [dir]
  (let [ws  (build-workspace dir)
        exp (read-edn (io/file dir "expected.edn"))
        idx (fn [doc] (:index (first (filter #(= doc (:uri %)) (mapcat val ws)))))]
    (doseq [[doc refs] exp
            :when (contains? refs :glued)]
      (testing (str (.getName dir) " " doc " glued")
        (is (= (:glued refs) (set (:glued (a/reports (idx doc) ws)))))))
    (doseq [[doc refs] exp
            [ref-str want] refs
            :when (string? ref-str)]
      (testing (str (.getName dir) " " doc " " ref-str)
        (let [idx    (:index (first (filter #(= doc (:uri %)) (mapcat val ws))))
              target (-> (p/parse ref-str) (q/blocks :ref) first q/children first)
              got    (resolution (a/resolve-target idx ws target))]
          (is (= want (select-keys got (keys want)))
              (str ref-str " → " got)))))))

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

(defn- run-lsp [file]
  (doseq [{:keys [name files outside init root steps]} (read-edn file)]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [base  (tmp-dir "medl-lsp")
            dir   (doto (io/file base "root") .mkdirs)
            odir  (doto (io/file base "outside") .mkdirs)
            fileof (fn [f] (if (str/starts-with? f "outside/") (io/file odir (subs f 8)) (io/file dir f)))
            uri   (fn [f] (uri-of (fileof f)))
            rel   (fn [u] (let [p (str (.toPath (java.io.File. (java.net.URI. u))))]
                            (cond (str/starts-with? p (str (.toPath dir) "/")) (subs p (inc (count (str (.toPath dir)))))
                                  (str/starts-with? p (str (.toPath odir) "/")) (str "outside/" (subs p (inc (count (str (.toPath odir))))))
                                  :else u)))
            _     (doseq [[f t] files] (let [x (io/file dir f)] (io/make-parents x) (spit x t)))
            _     (doseq [[f t] outside] (let [x (io/file odir f)] (io/make-parents x) (spit x t)))
            state (atom {:docs {}})
            open  (atom {})                    ; path -> editor text
            diags (atom {})                    ; path -> last published
            text-of (fn [f] (or (get @open f) (let [x (fileof f)] (when (.exists x) (slurp x)))))
            send! (fn [msg]
                    (let [[st outs] (lsp/process @state msg)]
                      (reset! state st)
                      (doseq [o outs :when (= "textDocument/publishDiagnostics" (:method o))]
                        (swap! diags assoc (rel (get-in o [:params :uri])) (get-in o [:params :diagnostics])))
                      (some #(when (and (contains? % :id) (= (:id msg) (:id %))) (:result %)) outs)))
            ids   (atom 0)]
        (send! {:id (swap! ids inc) :method "initialize"
                :params (cond-> {:initializationOptions (or init {})}
                          (contains? #{nil :uri} root) (assoc :rootUri (uri-of dir))
                          (= :folders root)  (assoc :workspaceFolders [{:uri (uri-of dir) :name "root"}]))})
        (send! {:method "initialized" :params {}})
        (doseq [{:keys [request doc at params diagnostics disk] :as step} steps]
          (cond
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
              (check-result step (seen (send! {:id (swap! ids inc) :method request :params ps}) rel text-of)))))))))

;; --- workflow cases --------------------------------------------------------

(defn- run-commits [file]
  (let [{:keys [config reqs cases]} (read-edn file)]
    (doseq [{:keys [name message files open stale-inspections expect]} cases]
      (testing (str (.. file getParentFile getName) "/" name)
        (let [got (set (map :req (wf/check {:message message :files files :reqs reqs :open open
                                            :stale-inspections stale-inspections} config)))]
          (is (= expect got) (str "commit case " name)))))))

(defn- run-trace [file]
  (doseq [{:keys [name spec tests inspections expect holds]} (:cases (read-edn file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [g   (wf/graph spec tests (or inspections {}))
            got (set (map (juxt :req :id) (wf/trace g)))]
        (is (= expect got) (str "trace case " name))
        (doseq [req holds, [doc tree] g]
          (is ((tree-checks req) tree) (str req " fails on graph document " doc ": " (pr-str tree))))))))

(defn- run-open [file]
  (doseq [{:keys [name before after last-deflate expect]} (:cases (read-edn file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [got (set (map (fn [{:keys [id status via]}] (if via [id status via] [id status]))
                          (wf/open-reqs before after (wf/escalated-in last-deflate))))]
        (is (= expect got) (str "open case " name))))))

(defn- run-lint [file]
  (doseq [{:keys [name spec expect]} (:cases (read-edn file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [got (set (map (juxt :req :where :severity) (wf/spec-lint spec)))]
        (is (= expect got) (str "lint case " name))))))

(defn- run-indexer [file]
  (doseq [{:keys [name areas files expect]} (:cases (read-edn file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory "medl-index" (make-array java.nio.file.attribute.FileAttribute 0)))]
        (doseq [[path text] files]
          (let [f (io/file dir path)] (io/make-parents f) (spit f text)))
        (let [got (set (map (juxt :id :satisfy) (wf/corpus-tests (.getPath dir) areas)))]
          (is (= expect got) (str "indexer case " name)))))))

(defn- run-report [file]
  (doseq [{:keys [name tool files message expect]} (:cases (read-edn file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory "medl-report" (make-array java.nio.file.attribute.FileAttribute 0)))
            msg (io/file dir ".git-msg")]
        (doseq [[path text] files]
          (let [f (io/file dir path)] (io/make-parents f) (spit f text)))
        (sh/with-sh-dir (.getPath dir)
          (sh/sh "git" "init" "-q")
          (sh/sh "git" "add" "--" ".")
          (spit msg (str message))
          (let [out  (java.io.StringWriter.)
                code (binding [*out* out *err* out]
                       (case tool
                         "trace"        (wf/trace-cmd)
                         "check-commit" (wf/check-commit (.getPath msg))))
                lines (str/split-lines (str out))]
            (when (contains? expect :exit)
              (is (= (:exit expect) code) (str "exit code; printed " out)))
            (doseq [needles (:lines expect)]
              (is (some (fn [l] (every? #(str/includes? l %) needles)) lines)
                  (str "a line holds " needles ", printed " out)))))))))

(defn- run-withdraw [file]
  (doseq [{:keys [name spec-before spec-after inspections-before inspections-after expect]} (:cases (read-edn file))]
    (testing (str (.. file getParentFile getName) "/" name)
      (is (= expect (set (wf/stale-inspections spec-before spec-after inspections-before inspections-after)))
          (str "withdraw case " name)))))

;; --- discovery -------------------------------------------------------------

(defn- case-dirs [] (filter #(.isDirectory %) (.listFiles root)))

(deftest golden-corpus
  (when (.isDirectory root)
    (doseq [dir (sort-by #(.getName %) (case-dirs))]
      (let [files (into #{} (map #(.getName %)) (.listFiles dir))]
        (cond
          (contains? files "cases.edn")     (run-cases (io/file dir "cases.edn"))
          (contains? files "render.edn")    (run-render (io/file dir "render.edn"))
          (contains? files "lsp.edn")       (run-lsp (io/file dir "lsp.edn"))
          (contains? files "cli.edn")       (run-cli (io/file dir "cli.edn"))
          (contains? files "commits.edn")   (run-commits (io/file dir "commits.edn"))
          (contains? files "trace.edn")     (run-trace (io/file dir "trace.edn"))
          (contains? files "open.edn")      (run-open (io/file dir "open.edn"))
          (contains? files "withdraw.edn")  (run-withdraw (io/file dir "withdraw.edn"))
          (contains? files "lint.edn")      (run-lint (io/file dir "lint.edn"))
          (contains? files "indexer.edn")   (run-indexer (io/file dir "indexer.edn"))
          (contains? files "report.edn")    (run-report (io/file dir "report.edn"))
          (and (contains? files "input.medl")
               (contains? files "expected.edn")) (run-document dir)
          (contains? files "expected.edn")  (run-workspace dir)
          :else (is false (str "golden case " (.getName dir) " has no recognised shape")))))))
