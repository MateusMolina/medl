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
     :agent-pattern \"(?im)^Co-Authored-By:.*Claude\"
     :former-names {\"deflate\" \"unfold\"}
     :indexer \"bb corpus-index\"}"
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
   "unfold"   #{:test :impl}
   "fix"      #{:test :impl}
   "test"     #{:test}
   "refactor" #{:impl}
   "tool"     #{}
   "chore"    #{}})

(def human-kinds #{"spec" "inspect"})

(def ^:private header-re #"^([A-Za-z]+)(\([^)]*\))?: \S")

(defn- declared-name
  "The kind name the first line of `message` declares, listed or not, or nil."
  [message]
  (second (re-find header-re (first (str/split-lines (str message))))))

(defn kind-of
  "The change kind a commit `message` in history is of (@workflow/change-kind):
  the name it declares when @workflow/kinds lists it, else the kind that name
  is a former name of in `former-names` ({former kind}), else nil. A listed
  name always names its own kind."
  [message former-names]
  (let [n (declared-name message)]
    (cond (contains? footprints n) n
          (contains? footprints (get former-names n)) (get former-names n))))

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

(defn- message-ref-lines
  "Every reference target @parser reads in a commit message
  (@workflow/desc-names), as [line target]: the line it stands on, from 0, and
  the target as \"doc/id\" or a bare \"id\". A path, a name holding a `.`,
  names no requirement, so it stays as written and matches none."
  [message]
  (for [r (:refs (a/index "message" (str message)))
        t (:targets r)]
    [(get-in r [:range :start :line])
     (if (namespace t) (str (namespace t) "/" (name t)) (name t))]))

(defn- message-refs
  "Every reference target in a commit message (`message-ref-lines`)."
  [message]
  (map second (message-ref-lines message)))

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
  content has :status \"R100\". :open lists the open requirements an unfold must
  name (@workflow/unfold-names); :stale-inspections the inspections the commit leaves
  in place although it opens what they satisfy (@workflow/inspection-withdraw);
  :merge? is true when the commit joins others, as a merge does, and then
  declares no kind and breaks none of these requirements.
  `config` is the project's workflow config
  ({:areas … :agent-pattern … :former-names …}). The commit is being made, so
  it must declare a listed name (@workflow/kind-declared); a former name is
  named as such."
  [{:keys [message files reqs open stale-inspections merge?]} {:keys [areas agent-pattern former-names]}]
  (let [named  (declared-name message)
        kind   (when (contains? footprints named) named)]
    (cond
      merge? []

      (and (nil? kind) (contains? footprints (get former-names named)))
      [(violation :kind-declared
                  (str "`" named "` is a former name of `" (get former-names named) "`; declare `"
                       (get former-names named) "`"))]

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

          (and (= kind "unfold") (seq (remove #(named? refs %) open)))
          (conj (violation :unfold-names
                           (str "an unfold must name every open requirement, as unfolded or escalated; missing: "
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

(defn- doc-tree
  "The tree of the document `doc` of the `spec` area, its path carried."
  [doc src]
  (into [:doc [:path (str "spec/" doc ".medl")]] (rest (p/parse src))))

(defn- keyed
  "{key (f block)} for every block of `tree` that has an endpoint
  (`endpoint-key`): the first block of a document to have one is the one it
  names."
  [tree f]
  (reduce (fn [m [b e]] (let [k (endpoint-key e)] (if (contains? m k) m (assoc m k (f b)))))
          {} (rest (filter #(some? (second %)) (map vector (q/blocks tree) (q/endpoints tree))))))

(declare doc-cache)

(defn spec-blocks
  "{key {:tag t :block b :refs #{key …}}} for every block of `docs` ({doc-name
  medl-source}) that carries an id, keyed by its document's path and the ids of
  its @analysis/endpoint (`endpoint-key`), and for every document, keyed by the
  bare `doc` keyword (@workflow/open): `:block` as compared for change
  (`canonical`), `:refs` the keys of the blocks its references resolve to in the
  specification's resolved workspace (@analysis/resolved-workspace).
  `cache` (`doc-cache`) keeps what one document gives, for the next
  specification that holds it unchanged."
  ([docs] (spec-blocks docs (doc-cache)))
  ([docs {:keys [tree blocks]}]
   (let [docs     (sort-by key docs)
         trees    (vec (for [[doc src] docs] (tree doc src)))
         resolved (a/resolve-workspace trees)
         refs-of  (fn [b] (set (for [r (q/refs b)
                                     c (q/child-blocks r)
                                     :when (= :resolved (q/tag c))]
                                 (endpoint-key (vec (rest c))))))
         refs     (into {} (map #(keyed % refs-of) resolved))]
     (into {} (for [[doc src] docs
                    [k v] (blocks doc src)]
                [k (if (= :doc (:tag v)) v (assoc v :refs (get refs k #{})))])))))

(defn- doc-cache
  "What `spec-blocks` reads from one document alone, kept by its name and text:
  `:tree` its tree (`doc-tree`), `:blocks` its blocks with no references
  resolved."
  []
  (let [tree (memoize doc-tree)]
    {:tree   tree
     :blocks (memoize (fn [doc src]
                        (let [t (tree doc src)]
                          (into {(keyword doc) {:tag :doc :block (canonical (into [:doc] (drop 2 t)))}}
                                (for [[k b] (keyed t identity)]
                                  [k {:tag (q/tag b) :block (canonical b)}])))))}))

(defn- req-ids
  "The requirements of `docs` ({doc-name medl-source}), as \"doc/id\" strings,
  read from their blocks (`doc-cache`) without resolving them."
  [docs {:keys [blocks]}]
  (set (for [[doc src] docs
             [k v] (blocks doc src)
             :when (= :req (:tag v))]
         (str (namespace k) "/" (name k)))))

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
  (if (namespace k) (str (namespace k) "+" (name k)) (name k)))

(defn index-text
  "What medl's own @workflow/indexer prints for `tests` ([{:id kw :satisfy
  [doc/id …]} …]): medl text with one `:test` block per test and its
  @workflow/satisfy relations, each target document-qualified."
  [tests]
  (apply str (for [{:keys [id satisfy]} tests]
               (str "[:test [#" (local-id id) "]"
                    (apply str (for [r satisfy] (str " [:satisfy @" (namespace r) "/" (name r) "]")))
                    "]\n"))))

(defn graph
  "The documents of the @workflow/relation-graph: those of `docs` (the
  specification, {doc-name medl-source}) at `spec/<doc>.medl`, those of
  `inspections` at `test/<doc>.medl`, and the document the @parser compiles
  from `index` (the medl text the indexer printed, or nil for none) at
  `index-path`, resolved together (@analysis/resolved-workspace)."
  ([docs index] (graph docs index {}))
  ([docs index inspections] (graph docs index inspections default-index-path))
  ([docs index inspections index-path]
   (let [compile (fn [path src] (into [:doc [:path path]] (rest (p/parse src))))
         at      (fn [dir [doc src]] (compile (str dir "/" doc ".medl") src))]
     (a/resolve-workspace
      (vec (concat (map #(at "spec" %) (sort-by key docs))
                   (map #(at "test" %) (sort-by key inspections))
                   (when index [(compile index-path index)])))))))

(defn- display-id
  "The id an endpoint is reported by: a test's own id, as its indexer wrote it,
  else `doc/id`, or `doc/a.id` for a longer one."
  [test? [p & ks :as e]]
  (if (and (test? e) (= 1 (count ks)))
    (first ks)
    (let [doc (a/basename p)] (if (seq ks) (keyword doc (str/join "." (map name ks))) (keyword doc)))))

(defn trace
  "Violations of @workflow/traceability in the documents `g` of the
  @workflow/relation-graph, each {:req :id :message}: a test by its own id,
  every other id document-qualified."
  [g]
  (let [eps-of    (fn [& tags] (set (for [d g, [b e] (map vector (q/blocks d) (q/endpoints d))
                                          :when (and (some #{(q/tag b)} tags) (q/id b))]
                                      e)))
        test-eps  (eps-of :test)
        shown     #(display-id test-eps %)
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

(defn escalated-in
  "The requirements an unfold's commit `message` names as escalated
  (@workflow/desc-escalated), as the targets of its references (\"doc/id\" or a
  bare \"id\", `message-ref-lines`) that stand on a line starting with
  `escalated:`. [] when `message` is not of kind `unfold` (`kind-of`, with the
  project's `former-names`)."
  ([message] (escalated-in message {}))
  ([message former-names]
   (if (not= "unfold" (kind-of message former-names))
     []
     (let [lines (vec (str/split-lines (str message)))]
       (vec (distinct (for [[l t] (message-ref-lines message)
                            :when (str/starts-with? (get lines l "") "escalated:")]
                        t)))))))

(defn- open-blocks
  "`open-reqs` over the blocks of two specifications (`spec-blocks`)."
  [b a escalated]
  (let [req? (fn [m id] (= :req (:tag (get m id))))
        ;; every block that changed or went, documents included (@workflow/open)
        changed (into (set (for [[id x] b :when (not= (:block x) (:block (get a id)))] id))
                      ;; a referenced block whose version at the unfold has no match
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
    (vec (sort-by (comp str :id) (concat direct by-ref esc)))))

(defn open-reqs
  "The requirements `after` opens against the one specification `before`, both
  {doc-name medl-source}, as though an unfold that named every requirement left
  `before`: [{:id doc/id :status :added|:removed|:changed|:ref|:escalated :via
  key?} …], sorted by id: `:ref` for one opened by a changed block it
  references, which `:via` names. `escalated` lists the references that unfold
  named as escalated (`escalated-in`); each requirement of `after` they name is
  open, unless it is open for another reason already."
  ([before after] (open-reqs before after []))
  ([before after escalated]
   (open-blocks (spec-blocks before) (spec-blocks after) escalated)))

(defn- topo-order
  "The changes of `history` that `tips` stand on, each after the changes it is
  made on. A parent `history` lacks, as in a shallow clone, is left out."
  [history tips]
  (loop [stack (vec (for [t tips :when (contains? history t)] [t false])) seen #{} out []]
    (if-let [[id done] (peek stack)]
      (cond done       (recur (pop stack) seen (conj out id))
            (seen id)  (recur (pop stack) seen out)
            :else      (recur (into (conj (pop stack) [id true])
                                    (for [p (:parents (history id))
                                          :when (and (contains? history p) (not (seen p)))]
                                      [p false]))
                              (conj seen id) out))
      out)))

(defn open-in-history
  "The open requirements (@workflow/open) of the specification `now`
  ({doc-name medl-source}) as it stands on the changes `tips` of `history`:
  {id {:parents [id …] :message s :spec {doc-name medl-source}}}, `:spec` needed
  for the changes of kind `unfold` only (`kind-of`, with the project's
  `former-names`), and forced when it is a delay. Each requirement is measured
  against its own last unfolds (@workflow/last-unfold), the unfolds that name it
  (@workflow/desc-names) with none after them that does. Returns [{:id doc/id :status … :via key? :since
  [id …]} …] sorted by id, the statuses of `open-reqs`, one per requirement and
  the first that applies (@workflow/open-report), `:since` its last unfolds."
  ([now history tips] (open-in-history now history tips {}))
  ([now history tips former-names]
   (let [cache    (doc-cache)
         order    (topo-order history tips)
         unfold?  (set (filter #(= "unfold" (kind-of (:message (history %)) former-names)) order))
         unfolds  (filter unfold? order)
         ;; the unfolds of each change's history
         before   (reduce (fn [m id]
                            (assoc m id (into #{} (mapcat #(cond-> (m %) (unfold? %) (conj %)))
                                              (filter m (:parents (history id))))))
                          {} order)
         now-b    (spec-blocks now cache)
         now-reqs (set (for [[k {:keys [tag]}] now-b :when (= :req tag)] (str (namespace k) "/" (name k))))
         ;; What an unfold names (@workflow/desc-names) is matched against more
         ;; than the requirements of its history: every requirement of `now` and
         ;; every requirement its references could name. The surplus never
         ;; changes the result: an unfold that names a requirement no
         ;; specification of its history held does not hold it either, so it
         ;; neither displaces an unfold that named it before nor makes it open,
         ;; and no specification needs parsing to find what an unfold names.
         names    (into {} (for [u unfolds
                                 :let [refs (message-refs (:message (history u)))
                                       ;; a bare name holding a `.` names nothing
                                       bare (remove #(re-find #"[/.]" %) refs)
                                       docs (when (seq bare) (keys (force (:spec (history u)))))]]
                             [u (set (filter #(named? refs %)
                                             (concat now-reqs
                                                     (filter #(str/includes? % "/") refs)
                                                     (for [d docs, t bare] (str d "/" t)))))]))
         last-of  (fn [r] (let [us (filter #((names %) r) unfolds)]
                            (vec (remove (fn [u] (some #(contains? (before %) u) us)) us))))
         against  (memoize (fn [u] (into {} (map (juxt :id identity))
                                         (open-blocks (spec-blocks (force (:spec (history u))) cache) now-b
                                                      (escalated-in (:message (history u)) former-names)))))
         status   (fn [st s] (filter #(= s (:status %)) st))]
     (vec (sort-by (comp str :id)
                   (for [r (into now-reqs (mapcat names unfolds))
                         :let [k    (keyword r)
                               lu   (last-of r)
                               st   (map #(get (against %) k) lu)
                               e    (cond
                                      (not (now-reqs r)) (first (status st :removed))
                                      (empty? lu)        {:id k :status :added}
                                      :else (or (first (status st :changed))
                                                (first (sort-by (comp str :via) (status st :ref)))
                                                (when (every? #(= :added (:status %)) st) (first st))
                                                (first (status st :escalated))))]
                         :when e]
                     (assoc e :since lu)))))))

;; --- the corpus ------------------------------------------------------------

(def ^:private per-case-files #{"cases.edn" "query.edn" "cli.edn" "lsp.edn" "highlight.edn" "commits.edn" "trace.edn" "open.edn" "withdraw.edn" "lint.edn" "indexer.edn" "report.edn"})

(defn corpus-tests
  "medl's own corpus, as its @workflow/indexer reads it (`index-text` prints
  it): every test of the conformance corpus under `root`'s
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

(defn- cat-file
  "Run `git cat-file` with `flag` on the object names `names`, one request
  each, in one process: the raw bytes it prints."
  ^bytes [flag names]
  (let [{:keys [exit out err]} (sh/sh "git" "cat-file" flag
                                      :in (str (str/join "\n" names) "\n") :out-enc :bytes)]
    (when-not (zero? exit) (throw (ex-info (str "git cat-file: " err) {})))
    out))

(defn- object-ids
  "The ids of the blobs the object names `names` (such as `rev:path`) name, as
  {name id}, those that name none left out."
  [names]
  (if (empty? names)
    {}
    (into {} (for [[n line] (map vector names (str/split-lines (String. (cat-file "--batch-check" names) "UTF-8")))
                   :let [[id type] (str/split line #" ")]
                   :when (= "blob" type)]
               [n id]))))

(defn- blobs
  "The texts of the blobs `ids`, as {id text}, read in one `git cat-file`."
  [ids]
  (if (empty? ids)
    {}
    (let [out (cat-file "--batch" ids)]
      (loop [at 0 acc {}]
        (if (>= at (alength out))
          acc
          (let [nl     (loop [i at] (if (= 10 (aget out i)) i (recur (inc i))))
                [id _ size] (str/split (String. out at (- nl at) "UTF-8") #" ")
                size   (Long/parseLong size)]
            (recur (+ nl 1 size 1)
                   (assoc acc id (String. out (inc nl) (int size) "UTF-8")))))))))

(defn history
  "The history (@workflow/history) of the commit `rev` as `open-in-history`
  takes it: {sha {:parents [sha …] :message s :spec {doc-name source}?}}, every
  commit `rev` stands on, `:spec` the documents of the `spec` area of each
  commit of kind `unfold` (`kind-of`, with `former-names`), as a delay: the
  first one forced reads them all from git. {} when `rev` is nil, as in a
  repository with no commit yet."
  [rev areas former-names]
  (if (nil? rev)
    {}
    (let [commits (into {} (for [rec (str/split (git "log" "--format=%H%x1f%P%x1f%B%x1e" rev) #"\x1e")
                                 :let [rec (str/triml rec)]
                                 :when (seq rec)
                                 :let [[h ps msg] (str/split rec #"\x1f" 3)]]
                             [h {:parents (vec (remove str/blank? (str/split (str ps) #" ")))
                                 :message (str msg)}]))
          unfolds (filter #(= "unfold" (kind-of (:message (commits %)) former-names)) (keys commits))
          specs   (delay
                    ;; every path of the area any commit touched, then each
                    ;; unfold's blob at it, each distinct blob read once
                    (let [paths (into (sorted-set)
                                      (filter #(= :spec (area-of areas %)))
                                      (str/split-lines (git "log" "-m" "--name-only" "--format=" rev)))
                          names (for [u unfolds, p paths] (str u ":" p))
                          ids   (object-ids names)
                          texts (blobs (distinct (vals ids)))]
                      (into {} (for [u unfolds]
                                 [u (into {} (for [p paths
                                                   :let [id (ids (str u ":" p))]
                                                   :when id]
                                               [(doc-name p) (texts id)]))]))))]
      (reduce (fn [m u] (assoc-in m [u :spec] (delay (get @specs u)))) commits unfolds))))

(defn- escalated-at
  "The references the unfold commit `rev` names as escalated; [] when `rev` is
  nil or not an unfold."
  [rev former-names]
  (if rev (escalated-in (git "log" "-1" "--format=%B" rev) former-names) []))

(defn strip-comments
  "A commit message without git's `#` comment lines."
  [message]
  (str/join "\n" (remove #(str/starts-with? % "#") (str/split-lines message))))

(defn- merging?
  "True while git makes a commit that joins others: a merge, its MERGE_HEAD set."
  []
  (try (git "rev-parse" "-q" "--verify" "MERGE_HEAD") true
       (catch clojure.lang.ExceptionInfo _ false)))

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
            former  (:former-names config)
            kind    (declared-name message)
            ;; read only when a kind asks for it
            hist    (delay (history head areas former))
            vs      (check {:message message
                            :files   (staged-files)
                            ;; a change names requirements of the specification it
                            ;; leaves or of one an unfold of its history left
                            ;; (@workflow/desc-names); only a fix asks, and the
                            ;; history only when the specification left has none
                            ;; the message names
                            :reqs    (when (= "fix" kind)
                                       (let [cache (doc-cache)
                                             left  (req-ids staged cache)]
                                         (if (some #(names-req? left %) (message-refs message))
                                           left
                                           (into left (mapcat #(req-ids (force (:spec %)) cache)
                                                              (filter :spec (vals @hist)))))))
                            :merge?  (merging?)
                            :open    (when (= "unfold" kind)
                                       (for [{:keys [id]} (open-in-history staged @hist (if head [head] []) former)]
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
    (assoc config :root root :index (or (:index config) default-index-path))))

(defn- run-indexer
  "The medl text the project's declared @workflow/indexer prints, run from
  `root` through the shell; nil when the project declares none. A command that
  fails stops the tool with what it printed on stderr."
  [{:keys [root indexer]}]
  (when indexer
    (let [{:keys [exit out err]} (sh/sh "sh" "-c" indexer :dir root)]
      (when-not (zero? exit)
        (throw (ex-info (str "the indexer `" indexer "` exited with " exit ": " (str/trim err)) {})))
      out)))

(defn- project-graph
  "The @workflow/relation-graph of the project in the working tree."
  [{:keys [root areas index] :as proj}]
  (graph (docs-now root areas :spec) (run-indexer proj) (docs-now root areas :inspection) index))

(defn index-cmd
  "Print the relation graph of the specification and the corpus as EDN."
  [& _]
  (prn (project-graph (project)))
  0)

(defn corpus-index-cmd
  "medl's own @workflow/indexer: print, as medl text, the tests of the corpus
  in the working tree's `test` area (`index-text`)."
  [& _]
  (let [{:keys [root areas]} (project)]
    (print (index-text (corpus-tests root areas)))
    (flush)
    0))

(defn trace-cmd
  "Report @workflow/traceability violations, all errors, and the errors and
  warnings of `spec-lint`, one line each (@workflow/check-report); exit 1 when
  there is an error.
  `--edn` prints them as data."
  [& args]
  (let [{:keys [root areas] :as proj} (project)
        vs   (trace (project-graph proj))
        lint (spec-lint (docs-now root areas :spec))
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
  "List the open requirements (@workflow/open-report): the working tree as it
  stands on HEAD, each requirement against its own last unfolds
  (`open-in-history`), or every one against the single commit `--since <rev>`.
  `--edn` prints them as data."
  [& args]
  (let [{:keys [root areas former-names]} (project)
        since (second (drop-while #(not= "--since" %) args))
        now   (docs-now root areas :spec)
        head  (head-rev)
        open  (if since
                (open-reqs (docs-at since areas :spec) now (escalated-at since former-names))
                (open-in-history now (history head areas former-names) (if head [head] []) former-names))]
    (if (some #{"--edn"} args)
      (prn open)
      (do (println (str "open" (when since (str " since " (subs since 0 (min 7 (count since))))) ": " (count open)))
          (doseq [{:keys [id status via since]} open]
            (println (str "  " (name status) "  " (fmt-id id) (when via (str "  via " (fmt-id via)))
                          (when (seq since)
                            (str "  since " (str/join " " (map #(subs % 0 (min 7 (count %))) since)))))))))
    0))
