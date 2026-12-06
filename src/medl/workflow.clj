;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.workflow
  "The specification workflow's checks and working-tree state (spec: @workflow).

  `check`, `trace`, `open-reqs`, `spec-lint` and `fingerprint` are pure over
  in-memory documents and commit data. `check-commit`, `trace-cmd`, `open-cmd`,
  `stamp-cmd`, `index-cmd`, `corpus-index-cmd` and `impl-test-cmd` wire them to
  the repository and `workflow.edn`:

    {:areas {:spec [\"spec/*.medl\"] :test [\"test/corpus/**\"]
             :inspection [\"test/inspections.medl\"]
             :state [\"test/state/*.medl\"] :escalation [\"escalations/*.medl\"]
             :impl [\"src/**\"]}
     :agent-pattern \"(?im)^Co-Authored-By:.*Claude\"
     :indexer \"bb corpus-index\"}"
  (:require [clojure.string :as str]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [medl.analyze :as a]
            [medl.parser :as p]
            [medl.query :as q])
  (:import [java.security MessageDigest]))

;; @workflow/kinds-table — the areas each kind may touch. Files in no area are
;; free in every kind; a chore may also rename a file inside an area. Only a
;; person may make the kinds in `human-kinds` (@workflow/spec-human).
(def footprints
  {"spec"     #{:spec :escalation}
   "inspect"  #{:inspection}
   "unfold"   #{:test :state :escalation :impl}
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

;; --- fingerprints (@workflow/fingerprint-normalize, @workflow/fingerprint-digest)

(defn normalize-block
  "Normalize a compiled @block/block before digesting (@workflow/fingerprint-normalize):
  drops a document's leading `[:path …]`, recursively normalizes child blocks,
  and in blocks other than `:code` and `:code-block` merges adjacent strings,
  collapses whitespace runs to a single ASCII space, omits blank string
  children, trims leading whitespace from a leading string child, and trims
  trailing whitespace from a trailing string child."
  [b]
  (if-not (q/block? b)
    b
    (let [tag  (first b)
          raw  (if (and (= :doc tag) (q/block? (second b)) (= :path (first (second b))))
                 (drop 2 b)
                 (rest b))
          kids (map normalize-block raw)]
      (if (#{:code :code-block} tag)
        (into [tag] kids)
        (let [merged (reduce (fn [acc p]
                               (if (and (string? p) (string? (peek acc)))
                                 (conj (pop acc) (str (peek acc) p))
                                 (conj acc p)))
                             [] kids)
              clean  (into []
                           (keep #(if (string? %)
                                    (let [s (str/replace % #"\s+" " ")]
                                      (when-not (str/blank? s) s))
                                    %))
                           merged)
              n      (count clean)
              trimmed (cond-> clean
                        (and (pos? n) (string? (first clean)))
                        (update 0 str/triml)
                        (and (pos? n) (string? (peek clean)))
                        (update (dec n) str/trimr))]
          (into [tag] trimmed))))))

(defn- escape-edn-string [s]
  (let [sb (StringBuilder. "\"")]
    (dotimes [i (count s)]
      (let [ch (.charAt ^String s i)
            cp (int ch)]
        (cond
          (= ch \\) (.append sb "\\\\")
          (= ch \") (.append sb "\\\"")
          (= ch \newline) (.append sb "\\n")
          (= ch \return) (.append sb "\\r")
          (= ch \tab) (.append sb "\\t")
          (< cp 0x20) (.append sb (format "\\u%04x" cp))
          :else (.append sb ch))))
    (.append sb "\"")
    (.toString sb)))

(defn- format-edn-char [ch]
  (let [cp (int ch)]
    (cond
      (= ch \newline) "\\newline"
      (= ch \return)  "\\return"
      (= ch \space)   "\\space"
      (= ch \tab)     "\\tab"
      (< cp 0x20)     (format "\\u%04x" cp)
      :else           (str "\\" ch))))

(defn canonical-edn
  "Canonical EDN string of an @block/edn-value (@workflow/fingerprint-digest)."
  [x]
  (cond
    (nil? x)            "nil"
    (boolean? x)        (if x "true" "false")
    (string? x)         (escape-edn-string x)
    (char? x)           (format-edn-char x)
    (keyword? x)        (str x)
    (symbol? x)         (str x)
    (or (float? x) (double? x))
    (str/replace (Double/toString (double x)) "E" "e")
    (number? x)         (pr-str x)
    (vector? x)         (str "[" (str/join " " (map canonical-edn x)) "]")
    (map? x)            (let [pairs (sort-by first q/string-compare
                                             (for [[k v] x] [(canonical-edn k) (canonical-edn v)]))]
                          (str "{" (str/join " " (map (fn [[k v]] (str k " " v)) pairs)) "}"))
    (set? x)            (str "#{" (str/join " " (sort q/string-compare (map canonical-edn x))) "}")
    (seq? x)            (str "(" (str/join " " (map canonical-edn x)) ")")
    (tagged-literal? x) (str "#" (:tag x) " " (canonical-edn (:form x)))
    :else               (pr-str x)))

(defn- sha256-hex [^String s]
  (let [md (MessageDigest/getInstance "SHA-256")]
    (.update md (.getBytes s "UTF-8"))
    (apply str (map #(format "%02x" (bit-and 0xff %)) (.digest md)))))

(defn fingerprint
  "The @workflow/fingerprint of a compiled @block/block: \"sha256:\" followed by
  the 64 lowercase hex digits of the SHA-256 of its canonical normalized EDN."
  [b]
  (str "sha256:" (sha256-hex (canonical-edn (normalize-block b)))))

;; --- helpers ---------------------------------------------------------------

(defn- violation [req msg] {:req req :message msg})

(defn- fmt-id [k] (str "@" (when (namespace k) (str (namespace k) "/")) (name k)))

(defn- key-str [k]
  (if (namespace k) (str (namespace k) "/" (name k)) (name k)))

(defn- endpoint-key
  "The keyword naming an endpoint `[path & ks]`: `:doc/k`, `:doc/a.k` for a
  longer endpoint, or bare `:doc` for a document."
  [[p & ks]]
  (let [doc (a/basename p)]
    (if (seq ks) (keyword doc (str/join "." (map name ks))) (keyword doc))))

(defn- report-line
  "One violation as the workflow's tools report it (@workflow/check-report):
  its severity, the requirement it violates, the offending block or change,
  and what is wrong."
  [{:keys [req severity where message]}]
  (str (name (or severity :error)) "  @workflow/" (name req) "  "
       (if (keyword? where) (fmt-id where) where) "  " message))

(defn- message-refs
  "Every reference target @parser reads in a commit message (@workflow/desc-names),
  as \"doc/id\" or bare \"id\"."
  [message]
  (for [r (:refs (a/index "message" (str message)))
        t (:targets r)]
    (if (namespace t) (str (namespace t) "/" (name t)) (name t))))

(defn- names-req?
  "True when `ref` names one of `reqs` (\"doc/id\" strings): exactly, or by a
  bare id that some document defines."
  [reqs ref]
  (or (contains? reqs ref)
      (some #(str/ends-with? % (str "/" ref)) reqs)))

(defn- qualify [doc k]
  (if (namespace k) k (keyword doc (name k))))

;; --- spec info and @current ------------------------------------------------

(defn- doc-tree [path src]
  (into [:doc [:path path]] (rest (p/parse src))))

(defn- keyed-endpoints
  "Map of {endpoint block} for every block of `tree` that carries an endpoint."
  [tree]
  (into {} (for [[b ep] (map vector (q/blocks tree) (q/endpoints tree))
                 :when ep]
             [ep b])))

(defn spec-info
  "Map of {endpoint {:tag t :key kw :fingerprint s :deps #{endpoint …}}} for
  every block with an endpoint (and every document) in `spec-docs`
  ({doc-name medl-source}). Fingerprints are computed before analysis adds
  children; `:deps` are the resolved endpoints of references in `@block/blocks-of`
  each `:req`, excluding itself."
  [spec-docs]
  (let [docs     (sort-by key spec-docs)
        raw      (vec (for [[doc src] docs] (doc-tree (str "spec/" doc ".medl") src)))
        raw-map  (into {} (mapcat keyed-endpoints raw))
        resolved (a/resolve-workspace raw)
        res-map  (into {} (mapcat keyed-endpoints resolved))]
    (into {}
          (for [[ep b] raw-map
                :let [tag (q/tag b)
                      rb  (get res-map ep)
                      deps (when (= :req tag)
                             (set (for [r (q/refs rb)
                                        :let [to (q/resolved r)]
                                        :when (and to (not= to ep))]
                                    to)))]]
            [ep (cond-> {:tag tag :key (endpoint-key ep) :fingerprint (fingerprint b)}
                  (= :req tag) (assoc :deps deps))]))))

(defn- req-ids-of [spec-docs]
  (set (for [[_ {:keys [tag key]}] (spec-info spec-docs)
             :when (= :req tag)]
         (key-str key))))

(defn- digest-val
  "The string of a well-formed `[:digest s]` block, or nil."
  [b]
  (when (and (q/block? b) (= :digest (q/tag b))
             (= 1 (count (q/children b))) (string? (first (q/children b))))
    (first (q/children b))))

(defn- parse-dep
  "Parse a `[:dep …]` child of a `[:unfolds …]` or `[:satisfy …]` block.
  Returns {:ref r :target kw :resolved ep? :digest s} when well-formed (sole
  `:ref` child and sole valid `[:digest s]` child), or nil when malformed."
  [dep]
  (let [kids    (q/children dep)
        refs    (filter #(and (q/block? %) (= :ref (q/tag %))) kids)
        digests (filter #(and (q/block? %) (= :digest (q/tag %))) kids)
        dval    (when (= 1 (count digests)) (digest-val (first digests)))]
    (when (and (= 1 (count refs)) dval)
      (let [r (first refs)]
        {:ref r :target (second r) :resolved (q/resolved r) :digest dval}))))

(defn current-status
  "Check whether a `[:unfolds …]` or `[:satisfy …]` child `c` is @workflow/current
  for requirement endpoint `req-ep` under `sinfo` (`spec-info`).
  Returns `{:ok? true}`, `{:ok? false :reason :changed}`, or
  `{:ok? false :reason :ref :via kw}`."
  [c req-ep sinfo]
  (let [info    (get sinfo req-ep)
        kids    (q/children c)
        has-str (some string? kids)
        refs    (filter #(and (q/block? %) (= :ref (q/tag %))) kids)
        digests (filter #(and (q/block? %) (= :digest (q/tag %))) kids)
        dval    (when (= 1 (count digests)) (digest-val (first digests)))
        deps    (filter #(and (q/block? %) (= :dep (q/tag %))) kids)
        parsed  (mapv parse-dep deps)]
    (cond
      (or (nil? info)
          (not= :req (:tag info))
          has-str
          (not= 1 (count refs))
          (not= req-ep (q/resolved (first refs)))
          (not= (:fingerprint info) dval)
          (some nil? parsed))
      {:ok? false :reason :changed}

      :else
      (let [expected  (:deps info)
            by-ep     (group-by :resolved parsed)
            bad-exp   (for [ep expected
                            :let [matches (get by-ep ep)]
                            :when (not (and (= 1 (count matches))
                                            (= (:fingerprint (get sinfo ep)) (:digest (first matches)))))]
                        (:key (get sinfo ep)))
            bad-rec   (for [{:keys [resolved target]} parsed
                            :when (or (nil? resolved)
                                      (not (contains? expected resolved))
                                      (> (count (get by-ep resolved)) 1))]
                        (if resolved (:key (get sinfo resolved)) target))
            failing   (distinct (concat bad-exp bad-rec))]
        (if (seq failing)
          {:ok? false :reason :ref :via (first (sort-by key-str q/string-compare failing))}
          {:ok? true})))))

;; --- the relation graph (@workflow/relation-graph) -------------------------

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
  "The documents of the @workflow/relation-graph resolved together
  (@analysis/resolved-workspace): `spec` at `spec/<doc>.medl`, `inspections` at
  `test/<doc>.medl`, `state` at `test/state/<doc>.medl`, `escalations` at
  `escalations/<doc>.medl`, and `index` (medl text, or nil) at `index-path`."
  ([docs index] (graph docs index {}))
  ([docs index inspections] (graph docs index inspections default-index-path))
  ([docs index inspections index-path] (graph docs index inspections index-path {} {}))
  ([docs index inspections index-path state escalations]
   (let [at (fn [dir [doc src]] (doc-tree (str dir "/" doc ".medl") src))]
     (a/resolve-workspace
      (vec (concat (map #(at "spec" %) (sort-by key docs))
                   (map #(at "test" %) (sort-by key inspections))
                   (map #(at "test/state" %) (sort-by key state))
                   (map #(at "escalations" %) (sort-by key escalations))
                   (when index [(doc-tree index-path index)])))))))

(defn- display-id
  "The id an endpoint is reported by: a test's own id, as its indexer wrote it,
  else `doc/id`, or `doc/a.id` for a longer one."
  [test? [p & ks :as e]]
  (if (and (test? e) (= 1 (count ks)))
    (first ks)
    (let [doc (a/basename p)] (if (seq ks) (keyword doc (str/join "." (map name ks))) (keyword doc)))))

(defn- blocks-with-where
  "For every block of `doc` matching one of `tags` (including id-less blocks),
  returns `{:block b :endpoint ep-or-nil :where kw}` where `:where` is its own
  endpoint display-id, else nearest enclosing block's id, else the document name."
  [doc test? tags]
  (let [dname (a/basename (q/path doc))
        eps   (zipmap (q/blocks doc) (q/endpoints doc))]
    (letfn [(walk [owner b]
              (let [ep    (get eps b)
                    cur   (or (when (q/id b) (display-id test? ep)) owner)
                    here  (when (tags (q/tag b))
                            [{:block b :endpoint ep :where (or cur (keyword dname))}])]
                (concat here (mapcat #(walk cur %) (q/child-blocks b)))))]
      (walk nil doc))))

(defn- settled-escalation? [b]
  (some #(= :settled (q/tag %)) (q/child-blocks b)))

(defn- strip-analysis
  "Remove `[:resolved …]` and `[:report …]` children added by analysis, for
  1-arity `trace` callers that did not pass precomputed `spec-info`."
  [b]
  (if-not (q/block? b)
    b
    (let [tag  (first b)
          kids (remove #(and (q/block? %)
                             (or (= :report (first %))
                                 (and (= :ref tag) (= :resolved (first %)))))
                       (rest b))]
      (into [tag] (map strip-analysis kids)))))

(defn- spec-info-from-graph [g]
  (let [sdocs (filter #(some (fn [b] (= :req (q/tag b))) (q/blocks %)) g)]
    (into {}
          (for [d sdocs
                [b ep] (map vector (q/blocks d) (q/endpoints d))
                :when ep
                :let [tag (q/tag b)
                      deps (when (= :req tag)
                             (set (for [r (q/refs b)
                                        :let [to (q/resolved r)]
                                        :when (and to (not= to ep))]
                                    to)))]]
            [ep (cond-> {:tag tag :key (endpoint-key ep) :fingerprint (fingerprint (strip-analysis b))}
                  (= :req tag) (assoc :deps deps))]))))

(defn trace
  "Violations of @workflow/traceability and @workflow/esc-no-stamp in the
  documents `g` of the @workflow/relation-graph, each {:req :id :message}."
  ([g] (trace g (spec-info-from-graph g)))
  ([g sinfo]
   (let [eps-of    (fn [& tags] (set (for [d g, [b e] (map vector (q/blocks d) (q/endpoints d))
                                           :when (and (some #{(q/tag b)} tags) (q/id b))]
                                       e)))
         test-eps  (eps-of :test)
         insp-eps  (eps-of :inspection)
         stamp-eps (eps-of :stamp)
         esc-eps   (eps-of :escalation)
         shown     #(display-id test-eps %)
         reqs      (eps-of :req)
         tests     (into test-eps insp-eps)
         es        (mapcat q/edges g)
         sat       (filter #(= :satisfy (:type %)) es)
         refs      (filter #(= :refines (:type %)) es)
         unfolds   (filter #(= :unfolds (:type %)) es)
         escs      (filter #(= :escalates (:type %)) es)
         all-insps (mapcat #(blocks-with-where % test-eps #{:inspection}) g)
         all-stamps (mapcat #(blocks-with-where % test-eps #{:stamp}) g)
         all-escs  (mapcat #(blocks-with-where % test-eps #{:escalation}) g)
         all-tests (mapcat #(blocks-with-where % test-eps #{:test}) g)
         ;; current :satisfy targets from inspections
         curr-insp-sat
         (set (for [{:keys [block endpoint]} all-insps
                    :when endpoint
                    c (q/child-blocks block)
                    :when (= :satisfy (q/tag c))
                    r (filter #(= :ref (q/tag %)) (q/child-blocks c))
                    :let [to (q/resolved r)]
                    :when (and to (:ok? (current-status c to sinfo)))]
                to))
         satisfied (into (set (for [{:keys [from to]} sat :when (test-eps from)] to))
                         curr-insp-sat)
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
         sat-from     (set (map :from sat))
         unfolds-from (set (map :from unfolds))
         escs-from    (set (map :from escs))
         ;; unsettled escalations and current stamps (@workflow/esc-no-stamp)
         unsettled-eps (set (for [{:keys [block endpoint]} all-escs
                                  :when (and endpoint (not (settled-escalation? block)))]
                              endpoint))
         unsettled-reqs (set (for [{:keys [from to]} escs
                                   :when (and (unsettled-eps from) (reqs to))]
                               to))
         curr-stamped-reqs
         (set (for [{:keys [block]} all-stamps
                    c (q/child-blocks block)
                    :when (= :unfolds (q/tag c))
                    r (filter #(= :ref (q/tag %)) (q/child-blocks c))
                    :let [to (q/resolved r)]
                    :when (and to (:ok? (current-status c to sinfo)))]
                to))
         stale-insps
         (distinct
          (for [{:keys [block where]} all-insps
                c (q/child-blocks block)
                :when (= :satisfy (q/tag c))
                :let [rs (filter #(= :ref (q/tag %)) (q/child-blocks c))
                      to (when (= 1 (count rs)) (q/resolved (first rs)))]
                :when (not (and to (:ok? (current-status c to sinfo))))]
            where))
         v (fn [req id msg] {:req req :id id :message msg})]
     (vec
      (concat
       (for [r (sort-by shown reqs) :when (not (covered? r #{}))]
         (v :trace-covered (shown r) "no test or current inspection satisfies this requirement"))
       (for [r (sort-by shown reqs) :when (reaches? r r #{})]
         (v :trace-acyclic (shown r) "this requirement refines itself through a cycle"))
       (for [{:keys [from to]} sat :when (not (and (tests from) (reqs to)))]
         (v :trace-endpoints (shown from) (str "satisfies " (shown to) ", which is not a requirement")))
       (for [{:keys [from to]} refs :when (not (and (reqs from) (reqs to)))]
         (v :trace-endpoints (shown from) (str "refines " (shown to) "; both ends must be requirements")))
       (for [{:keys [from to]} unfolds :when (not (and (stamp-eps from) (reqs to)))]
         (v :trace-endpoints (shown from) (str "unfolds " (shown to) ", which is not a requirement")))
       (for [{:keys [from to]} escs :when (not (and (esc-eps from) (reqs to)))]
         (v :trace-endpoints (shown from) (str "escalates " (shown to) ", which is not a requirement")))
       (for [{:keys [endpoint where]} (sort-by :where (concat all-tests all-insps))
             :when (not (and endpoint (sat-from endpoint)))]
         (v :trace-orphan where "this test or inspection satisfies no requirement"))
       (for [{:keys [endpoint where]} (sort-by :where all-stamps)
             :when (not (and endpoint (unfolds-from endpoint)))]
         (v :trace-orphan where "this stamp unfolds no requirement"))
       (for [{:keys [endpoint where]} (sort-by :where all-escs)
             :when (not (and endpoint (escs-from endpoint)))]
         (v :trace-orphan where "this escalation escalates no requirement"))
       (for [where (sort-by key-str q/string-compare stale-insps)]
         (v :trace-inspection-current where "this inspection's :satisfy record is not current"))
       (for [r (sort-by shown (filter curr-stamped-reqs unsettled-reqs))]
         (v :esc-no-stamp (shown r) "an unsettled escalation cannot coexist with a current stamp")))))))

;; --- working-tree open requirements (@workflow/open, @workflow/open-report)

(defn open-reqs
  "The open requirements (@workflow/open, @workflow/open-report) of the working
  tree holding `spec`, `state`, and `escalations` (each {doc-name medl-source}).
  Returns [{:id kw :status :removed|:escalated|:changed|:ref|:added|:settled
  :via kw?} …], sorted by @analysis/string-order of id."
  ([spec state] (open-reqs spec state {}))
  ([spec state escalations]
   (let [sinfo (spec-info spec)
         reqs  (set (for [[ep {:keys [tag]}] sinfo :when (= :req tag)] ep))
         g     (graph spec nil {} default-index-path state escalations)
         ;; Collect [:unfolds …] children from all :stamp blocks
         stamps (mapcat #(q/blocks % :stamp) g)
         {:keys [by-req removed]}
         (reduce (fn [acc stamp]
                   (reduce (fn [acc c]
                             (if (not= :unfolds (q/tag c))
                               acc
                               (let [rs (filter #(= :ref (q/tag %)) (q/child-blocks c))]
                                 (reduce (fn [acc r]
                                           (let [to (q/resolved r)]
                                             (if (reqs to)
                                               (update-in acc [:by-req to] (fnil conj []) c)
                                               (update acc :removed conj (second r)))))
                                         acc rs))))
                           acc (q/child-blocks stamp)))
                 {:by-req {} :removed #{}} stamps)
         ;; Collect unsettled & settled :escalates edges from :escalation blocks
         escs (for [d g, [b ep] (map vector (q/blocks d) (q/endpoints d))
                    :when (and (= :escalation (q/tag b)) (q/id b))]
                [ep (settled-escalation? b)])
         esc-map (into {} escs)
         all-edges (mapcat q/edges g)
         unsettled-reqs (set (for [{:keys [from to type]} all-edges
                                   :when (and (= :escalates type) (reqs to)
                                              (contains? esc-map from) (not (esc-map from)))]
                               to))
         settled-reqs   (set (for [{:keys [from to type]} all-edges
                                   :when (and (= :escalates type) (reqs to)
                                              (true? (esc-map from)))]
                               to))
         removed-entries (for [t removed] {:id t :status :removed})
         req-entries
         (for [ep reqs
               :let [k        (:key (sinfo ep))
                     cs       (get by-req ep)
                     statuses (map #(current-status % ep sinfo) cs)
                     ref-vias (keep #(when (= :ref (:reason %)) (:via %)) statuses)
                     entry    (cond
                                (unsettled-reqs ep)                        {:id k :status :escalated}
                                (some #(= :changed (:reason %)) statuses)  {:id k :status :changed}
                                (seq ref-vias)                             {:id k :status :ref
                                                                            :via (first (sort-by key-str q/string-compare ref-vias))}
                                (empty? cs)                                {:id k :status :added}
                                (settled-reqs ep)                          {:id k :status :settled})]
               :when entry]
           entry)]
     (vec (sort-by (comp key-str :id) q/string-compare (concat removed-entries req-entries))))))

;; --- stamp generation ------------------------------------------------------

(defn- spell-endpoint
  "Unambiguous medl reference spelling for a spec endpoint `[path & ks]`."
  [[p & ks]]
  (let [doc (a/basename p)]
    (if (seq ks)
      (str "@" doc "/" (str/join "." (map name ks)))
      (str "@" doc "/" doc))))

(defn- stamp-id [doc-name req-id]
  (str doc-name "-" (name req-id)))

(defn format-stamp
  "Render a single `@current` `:stamp` block for requirement endpoint `ep`
  under `sinfo`."
  [ep sinfo]
  (let [{:keys [key fingerprint deps]} (sinfo ep)
        doc   (namespace key)
        sid   (stamp-id doc (name key))
        sdeps (sort-by #(key-str (:key (sinfo %))) q/string-compare deps)]
    (str "[:stamp [#" sid "]\n"
         "  [:unfolds " (spell-endpoint ep) "\n"
         "    [:digest \"" fingerprint "\"]"
         (apply str (for [dep sdeps]
                      (str "\n    [:dep " (spell-endpoint dep) " [:digest \"" (:fingerprint (sinfo dep)) "\"]]")))
         "]]\n")))

(defn stamp-docs
  "Generate `{state-doc-name medl-source}` containing `@current` `:stamp` blocks
  for every requirement in `spec-docs` ({doc-name medl-source})."
  [spec-docs]
  (let [sinfo  (spec-info spec-docs)
        by-doc (group-by (fn [[_ {:keys [key]}]] (namespace key))
                         (filter (fn [[_ {:keys [tag]}]] (= :req tag)) sinfo))]
    (into {}
          (for [[doc entries] (sort-by key by-doc)]
            [(str "state-" doc)
             (str/join "\n" (for [[ep _] (sort-by (fn [[_ {:keys [key]}]] (key-str key)) q/string-compare entries)]
                              (format-stamp ep sinfo)))]))))

(defn format-inspection-satisfy
  "Render a `@current` `[:satisfy …]` child snippet for requirement endpoint `ep`
  under `sinfo`."
  [ep sinfo]
  (let [{:keys [fingerprint deps]} (sinfo ep)
        sdeps (sort-by #(key-str (:key (sinfo %))) q/string-compare deps)]
    (str "[:satisfy " (spell-endpoint ep) "\n"
         "  [:digest \"" fingerprint "\"]"
         (apply str (for [dep sdeps]
                      (str "\n  [:dep " (spell-endpoint dep) " [:digest \"" (:fingerprint (sinfo dep)) "\"]]")))
         "]")))

;; --- commit checks (@workflow/kinds, @workflow/unfold-stamp, @workflow/esc-transition)

(defn- unfold-children-raw
  "Set of parsed `[:unfolds …]` children across all `:stamp` blocks in `state-docs`."
  [state-docs]
  (set (for [[_ src] state-docs
             st (q/blocks (p/parse src) :stamp)
             c  (q/child-blocks st)
             :when (= :unfolds (q/tag c))]
         c)))

(defn- invalid-added-stamps
  "For an `unfold`, return non-current `[:unfolds …]` children added or modified
  between `state-before` and `state-after` against `spec` (@workflow/unfold-stamp)."
  [spec state-before state-after]
  (when (and spec (seq state-after))
    (let [before-raw (unfold-children-raw (or state-before {}))
          sinfo      (spec-info spec)
          reqs       (set (for [[ep {:keys [tag]}] sinfo :when (= :req tag)] ep))
          g          (graph spec nil {} default-index-path state-after {})
          ;; map each stamp document's parsed [:unfolds …] children alongside resolved ones
          raw-by-doc (into {} (for [[d src] state-after]
                                [(str "test/state/" d ".medl")
                                 (vec (for [st (q/blocks (p/parse src) :stamp)
                                            c  (q/child-blocks st)
                                            :when (= :unfolds (q/tag c))]
                                        c))]))]
      (vec
       (for [doc g
             :let [path (q/path doc)
                   raws (get raw-by-doc path)]
             :when raws
             :let [res  (vec (for [st (q/blocks doc :stamp)
                                   c  (q/child-blocks st)
                                   :when (= :unfolds (q/tag c))]
                               c))]
             [rc c] (map vector raws res)
             :when (not (contains? before-raw rc))
             :let [rs (filter #(= :ref (q/tag %)) (q/child-blocks c))
                   to (when (= 1 (count rs)) (q/resolved (first rs)))]
             :when (not (and to (reqs to) (:ok? (current-status c to sinfo))))]
         (or (when (seq rs) (second (first rs))) :unknown))))))

(defn- escalation-entries
  "Map of {[doc key] {:block b :settled? bool}} for every `:escalation` block
  in `esc-docs`."
  [esc-docs]
  (into {}
        (for [[doc src] esc-docs
              [idx b] (map-indexed vector (q/blocks (p/parse src) :escalation))]
          [[doc (or (q/id b) idx)] {:block b :settled? (boolean (settled-escalation? b))}])))

(defn- escalation-transition-violations
  "Violations of @workflow/esc-transition by an `unfold` change."
  [esc-before esc-after]
  (let [before (escalation-entries (or esc-before {}))
        after  (escalation-entries (or esc-after {}))]
    (vec
     (concat
      (for [[k {:keys [block settled?]}] before
            :let [a (get after k)]
            :when (if settled?
                    (and a (not= block (:block a)))
                    (or (nil? a) (not= block (:block a))))]
        (if settled?
          (violation :esc-transition "an unfold may not modify a settled escalation; remove it once handled")
          (violation :esc-transition "an unfold may not modify or remove an unsettled escalation")))
      (for [[k {:keys [settled?]}] after
            :when (and (not (contains? before k)) settled?)]
        (violation :esc-transition "an unfold may not add a settled escalation"))))))

(defn- esc-no-stamp-violations
  "Violations of @workflow/esc-no-stamp in the tree left by an `unfold`."
  [spec state-after esc-after]
  (when (and (seq spec) (seq state-after) (seq esc-after))
    (let [sinfo (spec-info spec)
          g     (graph spec nil {} default-index-path state-after esc-after)
          vs    (filter #(= :esc-no-stamp (:req %)) (trace g sinfo))]
      (mapv #(violation :esc-no-stamp (str (fmt-id (:id %)) ": " (:message %))) vs))))

(defn check
  "Violations of the workflow's commit-time requirements by one commit.

  `commit` is {:message str, :files [{:status s :path p :from p?} …], :reqs
  #{\"doc/id\" …}, :spec {doc src}?, :state-before {doc src}?, :state-after
  {doc src}?, :escalations-before {doc src}?, :escalations-after {doc src}?,
  :merge? bool}.
  `config` is {:areas … :agent-pattern …}."
  [{:keys [message files reqs spec state-before state-after escalations-before escalations-after merge?]}
   {:keys [areas agent-pattern]}]
  (let [named (declared-name message)
        kind  (when (contains? footprints named) named)]
    (cond
      merge? []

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
            refs    (message-refs message)
            bad-stamps (when (= kind "unfold")
                         (invalid-added-stamps spec state-before state-after))
            esc-vs     (when (= kind "unfold")
                         (escalation-transition-violations escalations-before escalations-after))
            no-st-vs   (when (= kind "unfold")
                         (esc-no-stamp-violations spec state-after escalations-after))]
        (cond-> []
          (seq outside)
          (conj (violation (keyword (str "kind-" kind))
                           (str kind " changes may not touch "
                                (str/join ", " (for [[p a] outside] (str p " (" (name a) ")"))))))

          (and (human-kinds kind) agent?)
          (conj (violation :spec-human (str kind " changes must be made by a person, not an agent")))

          (and (= kind "fix") (not-any? #(names-req? (set reqs) %) refs))
          (conj (violation :kind-fix "a fix must name a requirement it restores, as @doc/id"))

          (and (= kind "fix")
               (not-any? #(and (#{"A" "M"} (subs (:status %) 0 1))
                               (= :test (area-of areas (:path %))))
                         files))
          (conj (violation :kind-fix "a fix must add or strengthen a test"))

          (seq bad-stamps)
          (conj (violation :unfold-stamp
                           (str "every added or updated :unfolds child must be current: "
                                (str/join " " (map fmt-id bad-stamps)))))

          (seq esc-vs)
          (into esc-vs)

          (seq no-st-vs)
          (into no-st-vs))))))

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
  inline code, a code block or a comment, as [owner keyword]."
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
  "Violations of @workflow/req-id and @workflow/req-normative in `docs`
  ({doc-name medl-source}), each {:req :where :severity :message}."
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

;; --- the corpus ------------------------------------------------------------

(def ^:private per-case-files #{"cases.edn" "query.edn" "cli.edn" "lsp.edn" "highlight.edn" "commits.edn" "trace.edn" "open.edn" "fingerprint.edn" "lint.edn" "indexer.edn" "report.edn"})

(defn corpus-tests
  "medl's own corpus, as its @workflow/indexer reads it (`index-text` prints
  it): every test of the conformance corpus under `root`'s `:test` area, as
  [{:id kw :satisfy [doc/id …]} …]."
  [root areas]
  (let [rootp (.toPath (io/file root))
        rel   #(str/replace (str (.relativize rootp (.toPath %))) "\\" "/")
        dirs  (->> (file-seq (io/file root))
                   (filter #(and (.isFile %) (= :test (area-of areas (rel %)))))
                   (group-by #(.getParentFile %)))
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
            kind    (declared-name message)
            vs      (check {:message message
                            :files   (staged-files)
                            :reqs    (when (= "fix" kind) (req-ids-of staged))
                            :spec    (when (= "unfold" kind) staged)
                            :state-before (when (= "unfold" kind) (docs-at head areas :state))
                            :state-after  (when (= "unfold" kind) (docs-at ":" areas :state))
                            :escalations-before (when (= "unfold" kind) (docs-at head areas :escalation))
                            :escalations-after  (when (= "unfold" kind) (docs-at ":" areas :escalation))
                            :merge?  (merging?)}
                           config)]
        (binding [*out* *err*]
          (doseq [v vs]
            (println (str "commit-msg: " (report-line (assoc v :severity :error :where "this commit"))))))
        (if (seq vs) 1 0)))))

;; --- commands --------------------------------------------------------------

(defn impl-test-plan
  "Which implementation tests a change to `paths` must run
  (@workflow/impl-test-run)."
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
  `root` through the shell; nil when the project declares none."
  [{:keys [root indexer]}]
  (when indexer
    (let [{:keys [exit out err]} (sh/sh "sh" "-c" indexer :dir root)]
      (when-not (zero? exit)
        (throw (ex-info (str "the indexer `" indexer "` exited with " exit ": " (str/trim err)) {})))
      out)))

(defn- project-graph
  "The @workflow/relation-graph of the project in the working tree."
  [{:keys [root areas index] :as proj}]
  (graph (docs-now root areas :spec)
         (run-indexer proj)
         (docs-now root areas :inspection)
         index
         (docs-now root areas :state)
         (docs-now root areas :escalation)))

(defn index-cmd
  "Print the relation graph of the project as EDN."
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
  "Report @workflow/traceability and @workflow/esc-no-stamp violations, all
  errors, and the errors and warnings of `spec-lint`, one line each
  (@workflow/check-report); exit 1 when there is an error."
  [& args]
  (let [{:keys [root areas] :as proj} (project)
        spec (docs-now root areas :spec)
        vs   (trace (project-graph proj) (spec-info spec))
        lint (spec-lint spec)
        all  (into (mapv (fn [{:keys [id] :as v}] (assoc v :where id :severity :error)) vs) lint)]
    (if (some #{"--edn"} args)
      (prn all)
      (doseq [v all] (println (report-line v))))
    (if (some #(= :error (:severity %)) all) 1 0)))

(defn impl-test-cmd
  "Run the implementation tests of every part of the `impl` area that the
  working tree changes since HEAD, or since `--since <rev>`."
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
  "List the open requirements (@workflow/open-report) from the working tree.
  `--edn` prints them as data."
  [& args]
  (let [{:keys [root areas]} (project)
        spec  (docs-now root areas :spec)
        state (docs-now root areas :state)
        escs  (docs-now root areas :escalation)
        open  (open-reqs spec state escs)]
    (if (some #{"--edn"} args)
      (prn open)
      (do (println (str "open: " (count open)))
          (doseq [{:keys [id status via]} open]
            (println (str "  " (name status) "  " (fmt-id id) (when via (str "  via " (fmt-id via))))))))
    0))

(defn- state-dir [areas]
  (if-let [pat (first (:state areas))]
    (let [i (str/last-index-of pat "/")]
      (if i (subs pat 0 i) "."))
    "test/state"))

(defn- write-state-doc! [dir doc-name blocks]
  (let [f (io/file dir (str "state-" doc-name ".medl"))]
    (if (empty? blocks)
      (when (.exists f) (.delete f))
      (do (io/make-parents f)
          (spit f (str/join "\n" (map second (sort-by first q/string-compare blocks))))))))

(defn- render-preserved-child [x]
  (if (and (q/block? x) (= :dep (q/tag x)))
    (let [r (first (filter #(= :ref (q/tag %)) (q/child-blocks x)))
          d (first (filter #(= :digest (q/tag %)) (q/child-blocks x)))]
      (if (and r d)
        (str "[:dep @" (key-str (second r)) " " (canonical-edn d) "]")
        (canonical-edn x)))
    (canonical-edn x)))

(defn stamp-cmd
  "Write or update `@current` `:stamp` blocks in the `state` area:
  - `bb stamp --all` stamps every requirement without an unsettled escalation
    (and removes stamps for removed requirements).
  - `bb stamp @doc/id ...` stamps only the named requirements (or removes a
    stale stamp if `@doc/id` is no longer in the spec).
  - `bb stamp --inspection @doc/id` prints a ready-to-paste `[:satisfy …]`
    child for an inspection."
  [& args]
  (let [{:keys [root areas]} (project)
        spec  (docs-now root areas :spec)
        state (docs-now root areas :state)
        escs  (docs-now root areas :escalation)
        sinfo (spec-info spec)
        sdir  (io/file root (state-dir areas))
        by-k  (into {} (for [[ep {:keys [tag key]}] sinfo :when (= :req tag)] [(key-str key) ep]))
        clean-arg #(str/replace % #"^@" "")]
    (cond
      (= "--inspection" (first args))
      (do (doseq [a (rest args)
                  :let [k  (clean-arg a)
                        ep (get by-k k)]]
            (if ep
              (println (format-inspection-satisfy ep sinfo))
              (throw (ex-info (str "no requirement " a) {}))))
          0)

      (= "--all" (first args))
      (let [escalated (set (keep #(when (= :escalated (:status %)) (key-str (:id %)))
                                 (open-reqs spec state escs)))
            by-doc    (group-by (fn [[k _]] (first (str/split k #"/")))
                                (remove (fn [[k _]] (escalated k)) by-k))
            existing  (if (.exists sdir)
                        (set (for [f (file-seq sdir) :when (.isFile f)
                                   :let [n (.getName f)] :when (str/starts-with? n "state-")]
                               (subs n 6 (- (count n) 5))))
                        #{})]
        (doseq [d (into existing (keys by-doc))]
          (write-state-doc! sdir d
                            (for [[k ep] (get by-doc d)]
                              [k (format-stamp ep sinfo)])))
        0)

      (seq args)
      (let [targets (map clean-arg args)
            existing-by-doc
            (into {}
                  (for [[d src] state
                        :let [spec-doc (if (str/starts-with? d "state-") (subs d 6) d)
                              tree     (p/parse src)]]
                    [spec-doc
                     (into {}
                           (for [st (q/blocks tree :stamp)
                                 c  (q/child-blocks st)
                                 :when (= :unfolds (q/tag c))
                                 r  (filter #(= :ref (q/tag %)) (q/child-blocks c))
                                 :let [tk (key-str (second r))]]
                             [tk (str "[:stamp [#" (name (q/id st)) "]\n  [:unfolds @" tk
                                      (apply str (for [x (remove #(= :ref (q/tag %)) (q/children c))]
                                                   (str "\n    " (render-preserved-child x))))
                                      "]]\n")]))]))
            updated
            (reduce (fn [acc k]
                      (let [doc (first (str/split k #"/"))]
                        (if-let [ep (get by-k k)]
                          (assoc-in acc [doc k] (format-stamp ep sinfo))
                          (update acc doc dissoc k))))
                    existing-by-doc targets)]
        (doseq [doc (distinct (map #(first (str/split % #"/")) targets))]
          (write-state-doc! sdir doc (seq (get updated doc))))
        0)

      :else
      (do (binding [*out* *err*]
            (println "usage: bb stamp --all | bb stamp @doc/id ... | bb stamp --inspection @doc/id ..."))
          1))))
