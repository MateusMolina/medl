;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.workflow
  "The change-kind checks of the specification workflow (spec: @workflow/kinds,
  @workflow/spec-human).

  `check` is pure: a commit described as data — its message, its files and the
  requirement ids the specification defines — yields the violations, each keyed
  by the `:id` of the requirement it breaks. `check-commit` gathers that data
  from git and a project's `workflow.edn`, so the same check runs as a
  commit-msg hook and in tests:

    {:areas {:spec [\"spec/*.medl\"] :test [\"test/corpus/**\"] :impl [\"src/**\"]}
     :agent-pattern \"(?im)^Co-Authored-By:.*Claude\"}"
  (:require [clojure.string :as str]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [medl.analyze :as a]
            [medl.parser :as p]
            [medl.query :as q]))

;; @workflow/kinds-table — the areas each kind may touch. Files in no area are
;; free in every kind; a chore may also rename a file inside an area. Only a
;; person may make the kinds in `human-kinds` (@workflow/spec-human).
(def footprints
  {"spec"     #{:spec :inspection}
   "inspect"  #{:inspection}
   "deflate"  #{:test :impl}
   "fix"      #{:test :impl}
   "test"     #{:test}
   "refactor" #{:impl}
   "tool"     #{}
   "chore"    #{}})

(def human-kinds #{"spec" "inspect"})

(def ^:private header-re
  (re-pattern (str "^(" (str/join "|" (keys footprints)) ")(\\([^)]+\\))?: \\S")))

;; --- areas -----------------------------------------------------------------

(defn glob->regex
  "A path glob as a regex: `**` spans directories, `*` and `?` do not."
  [glob]
  (re-pattern
   (str "^"
        (-> glob
            (str/replace #"[.+()|^$\[\]{}\\]" #(str "\\" %))
            (str/replace "**/" "\u0001")
            (str/replace "**" "\u0002")
            (str/replace "*" "[^/]*")
            (str/replace "?" "[^/]")
            (str/replace "\u0001" "(?:.*/)?")
            (str/replace "\u0002" ".*"))
        "$")))

(defn area-of
  "The area `path` belongs to under `areas` ({area [glob …]}), or nil."
  [areas path]
  (some (fn [[area globs]]
          (when (some #(re-find (glob->regex %) path) globs) area))
        areas))

;; --- the check -------------------------------------------------------------

(defn- violation [req msg] {:req req :message msg})

(defn- fmt-id [k] (str "@" (when (namespace k) (str (namespace k) "/")) (name k)))

(defn- report-line
  "One violation as the workflow's tools report it (@workflow/check-report):
  its severity, the requirement it violates, the offending block or change,
  and what is wrong."
  [{:keys [req severity where message]}]
  (str (name (or severity :error)) "  @workflow/" (name req) "  "
       (if (keyword? where) (fmt-id where) where) "  " message))

(defn- message-refs
  "Every `@…` reference in a commit message, as a string without the `@`."
  [message]
  (map #(str/replace (second %) #"[.,;:)]+$" "")
       (re-seq #"@([A-Za-z0-9_.\-/]+)" message)))

(defn- names-req?
  "True when `ref` names one of `reqs` (\"doc/id\" strings): exactly, or by a
  bare id that some document defines."
  [reqs ref]
  (or (contains? reqs ref)
      (some #(str/ends-with? % (str "/" ref)) reqs)))

(defn- named?
  "True when one of `refs` names the requirement `id` (\"doc/id\"): in full, or
  by its bare id."
  [refs id]
  (let [bare (last (str/split id #"/"))]
    (some #(or (= % id) (= % bare)) refs)))

(defn check
  "Violations of the change-kind requirements by one commit.

  `commit` is {:message str, :files [{:status s :path p :from p?} …], :reqs
  #{\"doc/id\" …}, :open [\"doc/id\" …]}; a file's :status is git's letter
  (A M D R …), and :from is the old path of a rename. A rename with unchanged
  content has :status \"R100\". :open lists the open requirements a deflate must
  name (@workflow/deflate-names); :stale-inspections the inspections the commit leaves
  in place although it opens what they satisfy (@workflow/inspection-withdraw).
  `config` is the project's workflow config
  ({:areas … :agent-pattern …})."
  [{:keys [message files reqs open stale-inspections]} {:keys [areas agent-pattern]}]
  (let [header (first (str/split-lines (str message)))
        kind   (second (re-find header-re (str header)))]
    (cond
      (str/starts-with? (str header) "Merge ") []

      (nil? kind)
      [(violation :kind-declared
                  (str "the first line must start with one of "
                       (str/join ", " (keys footprints)) ", as `<kind>: <what>` or `<kind>(<scope>): <what>`"))]

      :else
      (let [allowed (footprints kind)
            pure-rename? #(= "R100" (:status %))
            outside (for [f files
                          p (distinct (remove nil? [(:from f) (:path f)]))
                          :let [area (area-of areas p)]
                          :when (and area
                                     (not (allowed area))
                                     (not (and (= kind "chore") (pure-rename? f))))]
                      [p area])
            agent?  (and agent-pattern (re-find (re-pattern agent-pattern) message))
            refs    (message-refs message)]
        (cond-> []
          (seq outside)
          (conj (violation (keyword (str "kind-" kind))
                           (str kind " changes may not touch "
                                (str/join ", " (for [[p a] outside] (str p " (" (name a) ")"))))))

          (and (human-kinds kind) agent?)
          (conj (violation :spec-human (str kind " changes must be made by a person, not an agent")))

          (seq stale-inspections)
          (conj (violation :inspection-withdraw
                           (str "this change opens requirements that these inspections satisfy; remove or rewrite them: "
                                (str/join " " (map #(str "@" (namespace %) "/" (name %)) stale-inspections)))))

          (and (= kind "fix") (not-any? #(names-req? (set reqs) %) refs))
          (conj (violation :kind-fix "a fix must name a requirement it restores, as @doc/id"))

          (and (= kind "fix")
               (not-any? #(and (#{"A" "M"} (subs (:status %) 0 1))
                               (= :test (area-of areas (:path %))))
                         files))
          (conj (violation :kind-fix "a fix must add or strengthen a test"))

          (and (= kind "deflate") (seq (remove #(named? refs %) open)))
          (conj (violation :deflate-names
                           (str "a deflate must name every open requirement, as deflated or escalated; missing: "
                                (str/join " " (map #(str "@" %) (remove #(named? refs %) open)))))))))))

;; --- the specification and the corpus as one graph -------------------------

(defn- qualify
  "`k` as a document-qualified keyword: a bare id gets `doc` as namespace."
  [doc k]
  (if (namespace k) k (keyword doc (name k))))

(defn- ref-target-ids [node]
  (mapcat (fn [r] (filter keyword? (q/children r))) (q/refs node)))

(defn- canonical
  "A block as compared for change (@workflow/open-compare): adjacent strings
  merged and whitespace runs collapsed, so source layout never counts."
  [x]
  (cond
    (and (vector? x) (keyword? (first x)))
    (let [kids (map canonical (rest x))
          merged (reduce (fn [acc p]
                           (if (and (string? p) (string? (peek acc)))
                             (conj (pop acc) (str (peek acc) p))
                             (conj acc p)))
                         [] kids)]
      (into [(first x)]
            (keep #(if (string? %) (let [s (str/replace % #"\s+" " ")] (when-not (str/blank? s) (str/trim s))) %))
            merged))
    :else x))

(defn- endpoint-key
  "The key of the block an endpoint `[path & ks]` names: `doc/k`, `doc/a.k`
  for a longer endpoint, or the bare `doc` keyword of a document."
  [[p & ks]]
  (let [doc (str/replace (last (str/split p #"/")) #"\.[^.]+$" "")]
    (if (seq ks) (keyword doc (str/join "." (map name ks))) (keyword doc))))

(defn spec-blocks
  "{key {:tag t :block b :refs #{key …}}} for every block of `docs` ({doc-name
  medl-source}) that carries an id, keyed by its document's path and the ids of
  its @analysis/endpoint (`endpoint-key`), and for every document, keyed by the
  bare `doc` keyword (@workflow/open): `:block` as compared for change
  (`canonical`), `:refs` the keys of the blocks its references resolve to in the
  specification's resolved workspace (@analysis/resolved-workspace)."
  [docs]
  (let [docs     (sort-by key docs)
        trees    (vec (for [[doc src] docs]
                        (into [:doc [:path (str "spec/" doc ".medl")]] (rest (p/parse src)))))
        resolved (a/resolve-workspace trees)
        refs-of  (fn [b] (set (for [r (q/refs b)
                                    c (q/child-blocks r)
                                    :when (= :resolved (q/tag c))]
                                (endpoint-key (vec (rest c))))))
        ;; the first block of a document to have an endpoint is the one it names
        keyed    (fn [tree f]
                   (reduce (fn [m [b e]] (let [k (endpoint-key e)] (if (contains? m k) m (assoc m k (f b)))))
                           {} (rest (filter #(some? (second %)) (map vector (q/blocks tree) (q/endpoints tree))))))
        refs     (into {} (map #(keyed % refs-of) resolved))]
    (merge
     (into {} (for [[[doc _] tree] (map vector docs trees)]
                [(keyword doc) {:tag :doc :block (canonical (into [:doc] (drop 2 tree)))}]))
     (into {} (for [tree trees
                    [k b] (keyed tree identity)]
                [k {:tag (q/tag b) :block (canonical b) :refs (get refs k #{})}])))))

(defn inspection-blocks
  "{doc/id {:block b :satisfy #{doc/id …}}} for every `:inspection` in `docs`
  ({doc-name medl-source}) (@workflow/inspection): the targets of the
  references in its `[:satisfy …]` children."
  [docs]
  (into {}
        (for [[doc src] docs
              b (q/blocks (p/parse src) :inspection)
              :let [i (q/id b)]
              :when i]
          [(qualify doc i) {:block   (canonical b)
                            :satisfy (set (for [c (q/child-blocks b)
                                                :when (= :satisfy (q/tag c))
                                                t (ref-target-ids c)]
                                            (qualify doc t)))}])))

(def default-index-path
  "Where the @workflow/indexer's document stands in the workspace, unless the
  project's `workflow.edn` declares another as `:index`."
  "test/index.medl")

(defn- local-id
  "A corpus test's id as an @analysis/id: `dir/name` becomes `dir+name`, as an
  id holds no `.` (@analysis/report-dotted-id)."
  [k]
  (keyword (if (namespace k) (str (namespace k) "+" (name k)) (name k))))

(defn index-doc
  "The @workflow/indexer's document for `tests` ([{:id doc/id :satisfy [doc/id …]}]):
  one `:test` per test, with its @workflow/satisfy relations, at `path`."
  [tests path]
  (with-meta
    (into [:doc [:path path]]
          (for [{:keys [id satisfy]} tests]
            (into [:test [:id (local-id id)]] (for [r satisfy] [:satisfy [:ref r]]))))
    {::test-ids (into {} (for [{:keys [id]} tests] [(local-id id) id]))}))

(defn graph
  "The documents of the @workflow/relation-graph: those of `docs` (the
  specification, {doc-name medl-source}) at `spec/<doc>.medl`, those of
  `inspections` at `test/<doc>.medl`, and the indexer's document of `tests`
  at `index-path`, resolved together (@analysis/resolved-workspace)."
  ([docs tests] (graph docs tests {}))
  ([docs tests inspections] (graph docs tests inspections default-index-path))
  ([docs tests inspections index-path]
   (let [at (fn [dir [doc src]] (into [:doc [:path (str dir "/" doc ".medl")]] (rest (p/parse src))))]
     (a/resolve-workspace
      (vec (concat (map #(at "spec" %) (sort-by key docs))
                   (map #(at "test" %) (sort-by key inspections))
                   [(index-doc tests index-path)]))))))

(defn- display-id
  "The id an endpoint is reported by: `doc/id`, `doc/a.id` for a longer one, or
  a corpus test's own id."
  [test-ids [p & ks]]
  (or (when (= 1 (count ks)) (get test-ids [p (first ks)]))
      (let [doc (a/basename p)] (if (seq ks) (keyword doc (str/join "." (map name ks))) (keyword doc)))))

(defn trace
  "Violations of @workflow/traceability in the documents `g` of the
  @workflow/relation-graph, each {:req :id :message}, every id
  document-qualified."
  [g]
  (let [test-ids  (into {} (for [d g, [k id] (::test-ids (meta d))] [[(q/path d) k] id]))
        shown     #(display-id test-ids %)
        eps-of    (fn [& tags] (set (for [d g, [b e] (map vector (q/blocks d) (q/endpoints d))
                                          :when (and (some #{(q/tag b)} tags) (q/id b))]
                                      e)))
        reqs      (eps-of :req)
        tests     (eps-of :test :inspection)
        es        (mapcat q/edges g)
        sat       (filter #(= :satisfy (:type %)) es)
        refs      (filter #(= :refines (:type %)) es)
        satisfied (set (map :to sat))
        refiners  (group-by :to refs)
        parents   (group-by :from refs)
        covered?  (fn cov [r seen]
                    (or (contains? satisfied r)
                        (and (not (seen r))
                             (seq (refiners r))
                             (every? #(cov (:from %) (conj seen r)) (refiners r)))))
        reaches?  (fn reach [from target seen]
                    (some (fn [{:keys [to]}]
                            (or (= to target)
                                (and (not (seen to)) (reach to target (conj seen to)))))
                          (parents from)))
        v         (fn [req id msg] {:req req :id id :message msg})]
    (vec
     (concat
      (for [r (sort-by shown reqs) :when (not (covered? r #{}))]
        (v :trace-covered (shown r) "no test satisfies this requirement"))
      (for [r (sort-by shown reqs) :when (reaches? r r #{})]
        (v :trace-acyclic (shown r) "this requirement refines itself through a cycle"))
      (for [{:keys [from to]} sat :when (not (and (tests from) (reqs to)))]
        (v :trace-endpoints (shown from) (str "satisfies " (shown to) ", which is not a requirement")))
      (for [{:keys [from to]} refs :when (not (and (reqs from) (reqs to)))]
        (v :trace-endpoints (shown from) (str "refines " (shown to) "; both ends must be requirements")))
      (for [t (sort-by shown tests) :when (not (contains? (set (map :from sat)) t))]
        (v :trace-orphan (shown t) "this test or inspection satisfies no requirement"))))))

;; --- requirements as text (@workflow/req-id, @workflow/req-normative) -------

(def ^:private rfc2119-re
  #"\b(?:MUST NOT|MUST|REQUIRED|SHALL NOT|SHALL|SHOULD NOT|SHOULD|NOT RECOMMENDED|RECOMMENDED|MAY|OPTIONAL)\b")

(defn- plain-text
  "The text of a node outside inline code, code blocks and comments
  (@parser/inline-notations): what a reader takes as words."
  [x]
  (cond (string? x) x
        (and (q/block? x) (#{:code :code-block :comment} (q/tag x))) " "
        (q/block? x) (str/join " " (map plain-text (q/children x)))
        :else ""))

(defn- rationale-keywords
  "Each RFC 2119 keyword in the rationale of `tree`, any text outside a `:req`,
  inline code, a code block or a comment, as [owner keyword]: `owner` the id of
  the nearest block around it that carries one, or nil."
  [tree]
  (letfn [(walk-block [owner b]
            (let [owner (or (q/id b) owner)]
              (mapcat (fn [x]
                        (cond (string? x) (map (fn [k] [owner k]) (re-seq rfc2119-re x))
                              (and (q/block? x) (#{:req :code :code-block :comment} (q/tag x))) nil
                              (q/block? x) (walk-block owner x)
                              :else nil))
                      (q/children b))))]
    (walk-block nil tree)))

(defn spec-lint
  "Violations of the requirements on a requirement's text in `docs` ({doc-name
  medl-source}), each {:req :where :severity :message}: a `:req` with no `:id`
  (@workflow/req-id) and one whose text has no RFC 2119 keyword
  (@workflow/req-normative) are errors; each keyword in @workflow/rationale, any
  content outside a `:req`, is a warning. `:where` names the offending block
  (@workflow/check-report): its doc/id, or for a block with no id the doc/id of
  the nearest block around it that has one, else the document's name."
  [docs]
  (vec
   (for [[doc src] (sort-by key docs)
         :let [tree (p/parse src)]
         v (concat
            (for [b (q/blocks tree :req)
                  :let [id (q/id b)
                        where (if id (qualify doc id) doc)]
                  v [(when-not id
                       {:req :req-id :where where :severity :error
                        :message "a requirement must carry an :id"})
                     (when (and id (not-any? #(= 1 (count (filter (fn [x] (some #{%} (q/ids x))) (q/blocks tree))))
                                             (q/ids b)))
                       {:req :req-id :where where :severity :error
                        :message "another block of this document carries the requirement's :id"})
                     (when-not (re-find rfc2119-re (plain-text b))
                       {:req :req-normative :where where :severity :error
                        :message "a requirement must state at least one RFC 2119 keyword"})]
                  :when v]
              v)
            (for [[owner k] (rationale-keywords tree)]
              {:req :req-normative :where (if owner (qualify doc owner) doc) :severity :warning
               :message (str "rationale uses the keyword " k)}))]
     v)))

(declare open-reqs)

(defn stale-inspections
  "The inspections a change leaves unchanged although it opens a requirement they
  satisfy (@workflow/inspection-withdraw): ids of `inspections-after` whose block equals
  their block in `inspections-before`. All four arguments are {doc-name source}."
  [spec-before spec-after inspections-before inspections-after]
  (let [opened (set (map :id (open-reqs spec-before spec-after)))
        rb     (inspection-blocks inspections-before)]
    (vec (sort (for [[id {:keys [block satisfy]}] (inspection-blocks inspections-after)
                     :when (some opened satisfy)
                     :when (= block (:block (get rb id)))]
                 id)))))

(def ^:private label-re #"(?i)^\s*(deflated|escalated|to inspect)\s*:")

(defn escalated-in
  "The requirements a deflate's commit `message` names as escalated
  (@workflow/deflate-names), as the strings its `@…` references give (\"doc/id\"
  or a bare \"id\"): every reference from an `escalated:` label up to the next
  label or blank line."
  [message]
  (loop [lines (str/split-lines (str message)), label nil, out []]
    (if-let [l (first lines)]
      (let [m      (re-find label-re l)
            label' (cond m (str/lower-case (second m))
                         (str/blank? l) nil
                         :else label)]
        (recur (rest lines) label'
               (if (= "escalated" label') (into out (message-refs (if m (subs l (count (first m))) l))) out)))
      (vec (distinct out)))))

(defn open-reqs
  "The open requirements (@workflow/open) going from `before` to `after`, both
  {doc-name medl-source}: [{:id doc/id :status :added|:removed|:changed|:ref|:escalated
  :via key?} …], sorted by id: `:ref` for one opened by a changed block it
  references, which `:via` names. `escalated` lists the references the last
  deflate named as escalated (`escalated-in`); each requirement of `after` they
  name is open, unless it is open for another reason already."
  ([before after] (open-reqs before after []))
  ([before after escalated]
  (let [b    (spec-blocks before)
        a    (spec-blocks after)
        req? (fn [m id] (= :req (:tag (get m id))))
        ;; every block that changed or went, documents included (@workflow/open)
        changed (into (set (for [[id x] b :when (not= (:block x) (:block (get a id)))] id))
                      ;; a referenced block whose version at the last deflate has no match
                      (remove #(contains? b %) (keys a)))
        direct (concat
                (for [id (keys a) :when (and (req? a id) (not (req? b id)))] {:id id :status :added})
                (for [id (keys b) :when (and (req? b id) (not (req? a id)))] {:id id :status :removed})
                (for [id (keys a) :when (and (req? a id) (req? b id)
                                             (not= (:block (get a id)) (:block (get b id))))]
                  {:id id :status :changed}))
        seen   (set (map :id direct))
        by-ref (for [[id x] a
                     :when (and (= :req (:tag x)) (not (seen id)))
                     ;; what it referenced before too: a block that went resolves to nothing now
                     :let [d (first (sort-by str (filter changed (disj (into (:refs x) (:refs (get b id))) id))))]
                     :when d]
                 {:id id :status :ref :via d})
        seen   (into seen (map :id by-ref))
        esc    (for [id (keys a)
                     :when (and (req? a id) (not (seen id))
                                (named? escalated (str (namespace id) "/" (name id))))]
                 {:id id :status :escalated})]
    (vec (sort-by (comp str :id) (concat direct by-ref esc))))))

;; --- the corpus ------------------------------------------------------------

(def ^:private per-case-files #{"cases.edn" "eval.edn" "cli.edn" "lsp.edn" "highlight.edn" "commits.edn" "trace.edn" "open.edn" "withdraw.edn" "lint.edn" "indexer.edn" "report.edn"})

(defn corpus-tests
  "The @workflow/indexer: every test of the conformance corpus under `root`'s
  `:test` area, as [{:id kw :satisfy [doc/id …]} …]. A case file
  (cases.edn, cli.edn, commits.edn, …) holds one test per case, each with its own
  `:satisfy`; any other case directory is one test, its `:satisfy` read from an
  optional `satisfy.edn`; its subdirectories are part of it."
  [root areas]
  (let [rootp (.toPath (io/file root))
        rel   #(str/replace (str (.relativize rootp (.toPath %))) "\\" "/")
        dirs  (->> (file-seq (io/file root))
                   (filter #(and (.isFile %) (= :test (area-of areas (rel %)))))
                   (group-by #(.getParentFile %)))
        ;; a directory inside a case directory is part of that case, not a test
        dirs  (into {} (remove (fn [[d _]] (some dirs (take-while some? (iterate #(.getParentFile %) (.getParentFile d)))))) dirs)]
    (vec
     (for [[dir files] (sort-by (comp str key) dirs)
           :let [names (set (map #(.getName %) files))
                 dname (.getName dir)
                 case-file (first (filter per-case-files names))]
           t (if case-file
               (let [data  (edn/read-string {:default tagged-literal} (slurp (io/file dir case-file)))
                     cases (if (map? data) (:cases data) data)]
                 (for [c cases] {:id (keyword dname (str (:name c))) :satisfy (vec (:satisfy c))}))
               [{:id (keyword dname)
                 :satisfy (if (names "satisfy.edn")
                            (vec (edn/read-string (slurp (io/file dir "satisfy.edn"))))
                            [])}])]
       t))))

;; --- git and config --------------------------------------------------------

(defn read-config
  "The project's `workflow.edn` in `root`, or nil when it has none."
  [root]
  (let [f (io/file root "workflow.edn")]
    (when (.exists f) (edn/read-string (slurp f)))))

(defn- git [& args]
  (let [{:keys [exit out err]} (apply sh/sh "git" args)]
    (when-not (zero? exit) (throw (ex-info (str "git " (str/join " " args) ": " err) {})))
    out))

(defn staged-files
  "The staged changes as check-ready file maps, renames detected."
  []
  (for [line (str/split-lines (git "diff" "--cached" "--name-status" "-M"))
        :when (seq line)
        :let [[status a b] (str/split line #"\t")]]
    (if b {:status status :from a :path b} {:status status :path a})))

(defn- doc-name [path] (str/replace (last (str/split path #"/")) #"\.[^.]+$" ""))

(defn docs-now
  "The documents of `area` in the working tree, as {doc-name source}."
  [root areas area]
  (let [rootp (.toPath (io/file root))]
    (into {} (for [f (file-seq (io/file root))
                   :when (.isFile f)
                   :let [rel (str/replace (str (.relativize rootp (.toPath f))) "\\" "/")]
                   :when (= area (area-of areas rel))]
               [(doc-name rel) (slurp f)]))))

(defn docs-at
  "The documents of `area` at git revision `rev` (\":\" for the index), as
  {doc-name source}; {} when `rev` is nil."
  [rev areas area]
  (if (nil? rev)
    {}
    (let [paths (if (= rev ":")
                  (git "ls-files")
                  (git "ls-tree" "-r" "--name-only" rev))]
      (into {} (for [path (str/split-lines paths)
                     :when (= area (area-of areas path))]
                 [(doc-name path) (git "show" (str (if (= rev ":") "" rev) ":" path))])))))

(defn- head-rev []
  (try (str/trim (git "rev-parse" "--verify" "-q" "HEAD")) (catch Exception _ nil)))

(defn last-deflate
  "The newest commit whose kind is `deflate`, or nil."
  []
  (let [h (str/trim (git "log" "-1" "--format=%H" "-E" "--grep=^deflate(\\(|:)"))]
    (when (seq h) h)))

(defn- escalated-at
  "The references the deflate commit `rev` names as escalated; [] when `rev` is
  nil or not a deflate."
  [rev]
  (let [msg (when rev (git "log" "-1" "--format=%B" rev))]
    (if (and msg (re-find #"^deflate(\(|:)" msg)) (escalated-in msg) [])))

(defn- req-strings [docs]
  (set (for [[id {:keys [tag]}] (spec-blocks docs) :when (= tag :req)]
         (str (namespace id) "/" (name id)))))

(defn strip-comments
  "A commit message without git's `#` comment lines."
  [message]
  (str/join "\n" (remove #(str/starts-with? % "#") (str/split-lines message))))

(defn check-commit
  "The commit-msg hook: check the message in `msg-file` against the staged
  changes. Returns an exit code; prints each violation."
  [msg-file]
  (let [root   (str/trim (git "rev-parse" "--show-toplevel"))
        config (read-config root)]
    (if-not config
      0
      (let [areas   (:areas config)
            message (strip-comments (slurp msg-file))
            staged  (docs-at ":" areas :spec)
            head    (head-rev)
            deflate? (re-find #"^deflate(\(|:)" message)
            vs      (check {:message message
                            :files   (staged-files)
                            :reqs    (req-strings staged)
                            :open    (when deflate?
                                       (for [{:keys [id]} (let [rev (last-deflate)]
                                                            (open-reqs (docs-at rev areas :spec) staged (escalated-at rev)))]
                                         (str (namespace id) "/" (name id))))
                            :stale-inspections (stale-inspections (docs-at head areas :spec) staged
                                                          (docs-at head areas :inspection) (docs-at ":" areas :inspection))}
                           config)]
        (binding [*out* *err*]
          (doseq [v vs]
            (println (str "commit-msg: " (report-line (assoc v :severity :error :where "this commit"))))))
        (if (seq vs) 1 0)))))

;; --- commands --------------------------------------------------------------

(defn impl-test-plan
  "Which implementation tests a change to `paths` must run
  (@workflow/impl-test-run): `impl-tests` maps each part of the `impl` area, a
  path glob, to its test command, or nil when it has none. Returns {:run
  [command …] :untested [glob …]}, each distinct, in the order of `impl-tests`."
  [paths impl-tests]
  (let [touched (filter (fn [[glob _]] (some #(re-find (glob->regex glob) %) paths)) impl-tests)]
    {:run      (vec (distinct (keep second touched)))
     :untested (vec (distinct (map first (remove second touched))))}))

(defn- project []
  (let [root   (str/trim (git "rev-parse" "--show-toplevel"))
        config (or (read-config root)
                   (throw (ex-info "no workflow.edn at the repository root" {})))]
    {:root root :areas (:areas config) :index (or (:index config) default-index-path)}))


(defn index-cmd
  "Print the relation graph of the specification and the corpus as EDN."
  [& _]
  (let [{:keys [root areas index]} (project)]
    (prn (graph (docs-now root areas :spec) (corpus-tests root areas) (docs-now root areas :inspection) index))
    0))

(defn trace-cmd
  "Report @workflow/traceability violations, all errors, and the errors and
  warnings of `spec-lint`, one line each (@workflow/check-report); exit 1 when
  there is an error.
  `--edn` prints them as data."
  [& args]
  (let [{:keys [root areas index]} (project)
        spec (docs-now root areas :spec)
        vs   (trace (graph spec (corpus-tests root areas) (docs-now root areas :inspection) index))
        lint (spec-lint spec)
        all  (into (mapv (fn [{:keys [id] :as v}] (assoc v :where id :severity :error)) vs) lint)]
    (if (some #{"--edn"} args)
      (prn all)
      (doseq [v all] (println (report-line v))))
    (if (some #(= :error (:severity %)) all) 1 0)))

(defn impl-test-cmd
  "Run the implementation tests of every part of the `impl` area that the
  working tree changes since HEAD, or since `--since <rev>`
  (@workflow/impl-test-run), as `workflow.edn`'s `:impl-tests` declares them;
  name the touched parts that declare none. Exit 1 when a command fails."
  [& args]
  (let [{:keys [root]} (project)
        tests (:impl-tests (read-config root))
        since (second (drop-while #(not= "--since" %) args))
        paths (distinct (concat (str/split-lines (git "diff" "--name-only" (or since "HEAD")))
                                (when-not since (str/split-lines (git "ls-files" "--others" "--exclude-standard")))))
        {:keys [run untested]} (impl-test-plan (remove str/blank? paths) tests)
        results (doall (for [cmd run]
                         (do (println (str "impl-test: " cmd))
                             (let [{:keys [exit out err]} (sh/sh "sh" "-c" cmd :dir root)]
                               (print out) (binding [*out* *err*] (print err)) (flush)
                               exit))))]
    (doseq [glob untested]
      (println (str "impl-test: " glob " declares no implementation tests; say what went untested")))
    (when (and (empty? run) (empty? untested))
      (println "impl-test: no part of the impl area changed"))
    (if (every? zero? results) 0 1)))

(defn open-cmd
  "List the open requirements (@workflow/open-report): the working tree against
  the last deflate, or against `--since <rev>`. `--edn` prints them as data."
  [& args]
  (let [{:keys [root areas]} (project)
        since (second (drop-while #(not= "--since" %) args))
        rev   (or since (last-deflate))
        open  (open-reqs (docs-at rev areas :spec) (docs-now root areas :spec) (escalated-at rev))]
    (if (some #{"--edn"} args)
      (prn open)
      (do (println (str "open since " (if rev (subs rev 0 (min 7 (count rev))) "the beginning")
                        ": " (count open)))
          (doseq [{:keys [id status via]} open]
            (println (str "  " (name status) "  " (fmt-id id) (when via (str "  via " (fmt-id via))))))))
    0))
