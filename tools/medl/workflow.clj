;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.workflow
  "The specification workflow's checks and working-tree state (workflow/workflow.medl).

  `check`, `complete-check`, `trace`, `open-reqs`, `spec-lint` and `fingerprint`
  are pure over in-memory documents and change data. `check-commit`,
  `check-change-cmd`, `check-complete-cmd`, `trace-cmd`, `open-cmd`,
  `stamp-cmd`, `index-cmd`, `corpus-index-cmd` and `impl-test-cmd` wire them to
  the repository and `workflow.edn`:

    {:areas {:spec [\"spec/*.medl\"] :test [\"test/corpus/**\"]
             :inspection [\"test/inspections.medl\"]
             :state [\"test/state/**/*.edn\"] :escalation [\"escalations/*.medl\"]
             :impl [\"src/**\"] :docs [\"README.md\" \"docs/**\"]}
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
;; free in every kind except docs.
(def footprints
  {"spec"        #{:spec :test :escalation}
   "inspect"     #{:inspection}
   "unfold"      #{:test :state :escalation :impl}
   "spec+unfold" #{:spec :test :state :escalation :impl}
   "fix"         #{:test :impl}
   "test"        #{:test}
   "refactor"    #{:impl}
   "workflow"    #{}
   "docs"        #{:docs}})

(def ^:private header-re #"^([A-Za-z]+(?:\+[A-Za-z]+)*)(\([^)]*\))?: \S")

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

(defn external-spec?
  "True when `path` matches any @workflow/path-pattern in `external-patterns`
  (optional project `:external-spec` patterns)."
  [external-patterns path]
  (boolean (some #(re-find (glob->regex %) path) external-patterns)))

;; --- fingerprints (@analysis/normal-form, @workflow/fingerprint-digest, @workflow/canonical-edn)

(defn normalize-block
  "Normalize a compiled @block/block before digesting (@analysis/normal-form),
  as `medl.query/normalized` does."
  [b]
  (q/normalized b))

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
  "Canonical EDN string of an @block/edn-value (@workflow/canonical-edn)."
  [x]
  (cond
    (nil? x)            "nil"
    (boolean? x)        (if x "true" "false")
    (string? x)         (escape-edn-string x)
    (char? x)           (format-edn-char x)
    (keyword? x)        (str x)
    (symbol? x)         (str x)
    (instance? Float x) (str/replace (Float/toString ^Float x) "E" "e")
    (double? x)         (str/replace (Double/toString ^Double x) "E" "e")
    (decimal? x)        (str/replace (pr-str x) "E" "e")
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

(defn endpoint-vector?
  "True when `x` is a vector of a string followed by zero or more keywords
  without a namespace (@workflow/state-format)."
  [x]
  (and (vector? x)
       (pos? (count x))
       (string? (first x))
       (every? #(and (keyword? %) (nil? (namespace %))) (rest x))))

(defn- compare-endpoints
  "Compare two endpoint vectors by @analysis/sequence-order of their items
  compared in @analysis/string-order, keywords without their `:`."
  [a b]
  (q/sequence-compare q/string-compare
                      (cons (str (first a)) (map name (rest a)))
                      (cons (str (first b)) (map name (rest b)))))

(defn parse-state-file
  "Read a `state` file's text as a single top-level EDN map whose keys are
  endpoint vectors (@workflow/state-format). Returns `{:ok? true :map m}` or
  `{:ok? false :reason str}`."
  [src]
  (try
    (let [r   (java.io.PushbackReader. (java.io.StringReader. (str src)))
          eof (Object.)
          v1  (edn/read {:eof eof :default tagged-literal} r)]
      (cond
        (identical? v1 eof)
        {:ok? false :reason "state file is empty; expected a single top-level EDN map"}

        (not (identical? eof (edn/read {:eof eof :default tagged-literal} r)))
        {:ok? false :reason "state file holds more than one top-level EDN form"}

        (not (map? v1))
        {:ok? false :reason "state file top-level form is not an EDN map"}

        (not (every? endpoint-vector? (keys v1)))
        {:ok? false :reason "state file map keys must be endpoint vectors [path & simple-keywords]"}

        :else
        {:ok? true :map v1}))
    (catch Exception e
      {:ok? false :reason (str "state file is not valid EDN: " (.getMessage e))})))

(defn- doc-path
  "Normalize a document map key `k` to a workspace path under `dir`, unless `k`
  already ends in `.medl`."
  [dir k]
  (if (str/ends-with? k ".medl") k (str dir "/" k ".medl")))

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
  ({doc-or-path medl-source}). Fingerprints are computed before analysis adds
  children; `:deps` are the resolved endpoints of references in `@block/blocks-of`
  each `:req`, excluding itself."
  [spec-docs]
  (let [docs     (sort-by key spec-docs)
        raw      (vec (for [[doc src] docs] (doc-tree (doc-path "spec" doc) src)))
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

(defn- valid-deps-map?
  "True when `m` is a map from endpoint vectors to strings."
  [m]
  (and (map? m)
       (every? (fn [[k v]] (and (endpoint-vector? k) (string? v))) m)))

(defn stamp-current-status
  "Check whether an EDN @workflow/stamp entry `[ep v]` is @workflow/current for
  requirement endpoint `ep` under `sinfo` (`spec-info`) and optional
  `req-tests` ({test-endpoint test-digest} for tests satisfying `ep`).
  Returns `{:ok? true}`, `{:ok? false :reason :changed}`,
  `{:ok? false :reason :ref :via endpoint}`, or
  `{:ok? false :reason :test :via endpoint}`."
  ([ep v sinfo] (stamp-current-status ep v sinfo nil))
  ([ep v sinfo req-tests]
   (let [info (get sinfo ep)]
     (cond
       (or (nil? info)
           (not= :req (:tag info))
           (not (map? v))
           (not= (:fingerprint info) (:digest v))
           (and (contains? v :deps) (not (valid-deps-map? (:deps v))))
           (and (contains? v :tests) (not (valid-deps-map? (:tests v)))))
       {:ok? false :reason :changed}

       :else
       (let [expected (:deps info)
             recorded (or (:deps v) {})
             bad-exp  (for [dep expected
                            :when (not= (:fingerprint (get sinfo dep)) (get recorded dep))]
                        dep)
             bad-rec  (for [[dep _] recorded
                            :when (not (contains? expected dep))]
                        dep)
             failing-deps (distinct (concat bad-exp bad-rec))]
         (if (seq failing-deps)
           {:ok? false :reason :ref :via (first (sort compare-endpoints failing-deps))}
           (let [rec-tests (:tests v)
                 failing-tests (when (seq rec-tests)
                                 (for [[t-ep d] rec-tests
                                       :let [cur-d (get req-tests t-ep)]
                                       :when (or (nil? cur-d) (not= cur-d d))]
                                   t-ep))]
             (if (seq failing-tests)
               {:ok? false :reason :test :via (first (sort compare-endpoints failing-tests))}
               {:ok? true}))))))))

(defn- digest-val
  "The string of a well-formed `[:digest s]` block, or nil."
  [b]
  (when (and (q/block? b) (= :digest (q/tag b))
             (= 1 (count (q/children b))) (string? (first (q/children b))))
    (first (q/children b))))

(defn- test-digest
  "The string `d` of the sole `[:digest d]` child of a `:test` block, or nil
  (@workflow/test-digest)."
  [b]
  (let [ds (filter #(and (q/block? %) (= :digest (q/tag %))) (q/children b))]
    (when (= 1 (count ds))
      (digest-val (first ds)))))

(defn- parse-dep
  "Parse a `[:dep …]` child of an inspection's `[:satisfy …]` block.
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

(defn inspection-current-status
  "Check whether a `[:satisfy …]` child `c` of an @workflow/inspection is
  @workflow/current for requirement endpoint `req-ep` under `sinfo` (`spec-info`).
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
  [doc/id …] :digest str?} …]): medl text with one `:test` block per test, its
  `[:digest d]` child (@workflow/indexer-digest) when present, and its
  @workflow/satisfy relations, each target document-qualified."
  [tests]
  (apply str (for [{:keys [id digest satisfy]} tests]
               (str "[:test [#" (local-id id) "]"
                    (when digest (str " [:digest " (escape-edn-string digest) "]"))
                    (apply str (for [r satisfy] (str " [:satisfy @" (namespace r) "/" (name r) "]")))
                    "]\n"))))

(defn graph
  "The documents of the @workflow/relation-graph resolved together
  (@analysis/resolved-workspace): `spec` at `spec/<doc>.medl`, `inspections` at
  `test/<doc>.medl`, `escalations` at `escalations/<doc>.medl`, and `index`
  (medl text, or nil) at `index-path`."
  ([docs index] (graph docs index {}))
  ([docs index inspections] (graph docs index inspections default-index-path))
  ([docs index inspections index-path] (graph docs index inspections index-path {}))
  ([docs index inspections index-path escalations]
   (let [at (fn [dir [doc src]] (doc-tree (doc-path dir doc) src))]
     (a/resolve-workspace
      (vec (concat (map #(at "spec" %) (sort-by key docs))
                   (map #(at "test" %) (sort-by key inspections))
                   (map #(at "escalations" %) (sort-by key escalations))
                   (when index [(doc-tree index-path index)])))))))

(defn- tests-by-req
  "Map of {req-endpoint {test-endpoint test-digest-or-nil}} for every `:test`
  block in resolved graph `g` that satisfies a requirement."
  [g]
  (let [test-digests (into {}
                           (for [d g, [b ep] (map vector (q/blocks d) (q/endpoints d))
                                 :when (and (= :test (q/tag b)) (q/id b))]
                             [ep (test-digest b)]))]
    (reduce (fn [acc {:keys [type from to]}]
              (if (and (= :satisfy type) (contains? test-digests from))
                (assoc-in acc [to from] (get test-digests from))
                acc))
            {}
            (mapcat q/edges g))))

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

(defn- endpoint-checker
  "A function from an @query/edge of the documents `g` to what its relation
  type asks of its ends and it breaks, {:req :id :message}, or nil
  (@workflow/trace-satisfy, @workflow/trace-refines, @workflow/trace-escalates)."
  [g external-spec]
  (let [eps-of   (fn [tag] (set (for [d g, [b e] (map vector (q/blocks d) (q/endpoints d))
                                      :when (and (= tag (q/tag b)) (q/id b))]
                                  e)))
        test-eps (eps-of :test)
        tests    (into test-eps (eps-of :inspection))
        escs     (eps-of :escalation)
        reqs     (eps-of :req)
        internal (set (remove #(external-spec? external-spec (first %)) reqs))
        shown    #(display-id test-eps %)]
    (fn [{:keys [type from to]}]
      (let [[req msg] (case type
                        :satisfy   (when-not (and (tests from) (reqs to))
                                     [:trace-satisfy (str "satisfies " (shown to) ", which is not a requirement")])
                        :refines   (when-not (and (reqs from) (reqs to))
                                     [:trace-refines (str "refines " (shown to) "; both ends must be requirements")])
                        :escalates (when-not (and (escs from) (internal to))
                                     [:trace-escalates (str "escalates " (shown to) ", which is not an internal requirement")])
                        nil)]
        (when req {:req req :id (shown from) :message msg})))))

(defn trace
  "Violations of @workflow/traceability, @workflow/state-format and
  @workflow/esc-no-stamp over the documents `g` of the @workflow/relation-graph,
  `sinfo` (`spec-info`), EDN `state` ({path edn-source}), and `external-spec`
  path patterns, each {:req :id :message}."
  ([g] (trace g (spec-info-from-graph g) {} nil))
  ([g sinfo] (trace g sinfo {} nil))
  ([g sinfo state] (trace g sinfo state nil))
  ([g sinfo state external-spec]
   (let [eps-of    (fn [& tags] (set (for [d g, [b e] (map vector (q/blocks d) (q/endpoints d))
                                           :when (and (some #{(q/tag b)} tags) (q/id b))]
                                       e)))
         test-eps  (eps-of :test)
         shown     #(display-id test-eps %)
         reqs      (eps-of :req)
         ext-req?  #(external-spec? external-spec (first %))
         internal-reqs (set (remove ext-req? reqs))
         es        (mapcat q/edges g)
         sat       (filter #(= :satisfy (:type %)) es)
         refs      (filter #(= :refines (:type %)) es)
         escs      (filter #(= :escalates (:type %)) es)
         all-insps (mapcat #(blocks-with-where % test-eps #{:inspection}) g)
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
                    :when (and to (:ok? (inspection-current-status c to sinfo)))]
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
         sat-from  (set (map :from sat))
         escs-from (set (map :from escs))
         ;; EDN state files (@workflow/state-format) and current stamps
         parsed-state (for [[path src] (sort-by key state)]
                        [path (parse-state-file src)])
         bad-state    (for [[path res] parsed-state :when (not (:ok? res))]
                        [path (:reason res)])
         ;; unsettled escalations and current stamps (@workflow/esc-no-stamp)
         unsettled-eps (set (for [{:keys [block endpoint]} all-escs
                                  :when (and endpoint (not (settled-escalation? block)))]
                              endpoint))
         unsettled-reqs (set (for [{:keys [from to]} escs
                                   :when (and (unsettled-eps from) (internal-reqs to))]
                               to))
         tbyr (tests-by-req g)
         curr-stamped-reqs
         (set (for [[_ res] parsed-state
                    :when (:ok? res)
                    [ep v] (:map res)
                    :when (and (internal-reqs ep) (:ok? (stamp-current-status ep v sinfo (get tbyr ep))))]
                ep))
         stale-insps
         (distinct
          (for [{:keys [block where]} all-insps
                c (q/child-blocks block)
                :when (= :satisfy (q/tag c))
                :let [rs (filter #(= :ref (q/tag %)) (q/child-blocks c))
                      to (when (= 1 (count rs)) (q/resolved (first rs)))]
                :when (not (and to (:ok? (inspection-current-status c to sinfo))))]
            where))
         v (fn [req id msg] {:req req :id id :message msg})]
     (vec
      (concat
       (for [r (sort-by shown internal-reqs) :when (not (covered? r #{}))]
         (v :trace-covered (shown r) "no test or current inspection satisfies this requirement"))
       (for [r (sort-by shown reqs) :when (reaches? r r #{})]
         (v :trace-acyclic (shown r) "this requirement refines itself through a cycle"))
       (keep (endpoint-checker g external-spec) es)
       (for [{:keys [endpoint where]} (sort-by :where (concat all-tests all-insps))
             :when (not (and endpoint (sat-from endpoint)))]
         (v :trace-orphan where "this test or inspection satisfies no requirement"))
       (for [{:keys [endpoint where]} (sort-by :where all-escs)
             :when (not (and endpoint (escs-from endpoint)))]
         (v :trace-orphan-escalation where "this escalation escalates no requirement"))
       (for [where (sort-by key-str q/string-compare stale-insps)]
         (v :trace-inspection-current where "this inspection's :satisfy record is not current"))
       (for [[path reason] bad-state]
         (v :state-format path reason))
       (for [r (sort-by shown (filter curr-stamped-reqs unsettled-reqs))]
         (v :esc-no-stamp (shown r) "an unsettled escalation cannot coexist with a current stamp")))))))

;; --- working-tree open requirements (@workflow/open, @workflow/open-report)

(defn open-reqs
  "The open requirements (@workflow/open, @workflow/open-report) of the working
  tree holding `spec` ({doc-or-path medl-source}), `state` ({path edn-source}),
  `escalations` ({doc-or-path medl-source}), optional `external-spec` path
  patterns, optional `index` (indexer medl text), and optional `index-path`.
  Returns [{:endpoint ep :id kw :status :removed|:escalated|:changed|:ref|:test|:added|:settled
  :via kw? :via-endpoint ep?} …], ordered by @analysis/sequence-order of `:endpoint`."
  ([spec state] (open-reqs spec state {} nil nil default-index-path))
  ([spec state escalations] (open-reqs spec state escalations nil nil default-index-path))
  ([spec state escalations external-spec] (open-reqs spec state escalations external-spec nil default-index-path))
  ([spec state escalations external-spec index] (open-reqs spec state escalations external-spec index default-index-path))
  ([spec state escalations external-spec index index-path]
   (let [sinfo (spec-info spec)
         reqs  (set (for [[ep {:keys [tag]}] sinfo
                          :when (and (= :req tag)
                                     (not (external-spec? external-spec (first ep))))]
                      ep))
         ;; Collect EDN stamp entries across all valid state files
         {:keys [by-req removed]}
         (reduce (fn [acc [_ src]]
                   (let [res (parse-state-file src)]
                     (if-not (:ok? res)
                       acc
                       (reduce (fn [acc [k v]]
                                 (if (reqs k)
                                   (update-in acc [:by-req k] (fnil conj []) v)
                                   (update acc :removed conj k)))
                               acc (:map res)))))
                 {:by-req {} :removed #{}}
                 (sort-by key state))
         ;; Collect unsettled & settled :escalates edges and :test digests/satisfies
         g     (graph spec index {} (or index-path default-index-path) escalations)
         tbyr  (tests-by-req g)
         escs  (for [d g, [b ep] (map vector (q/blocks d) (q/endpoints d))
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
         removed-entries (for [ep removed]
                           {:endpoint ep :id (endpoint-key ep) :status :removed})
         req-entries
         (for [ep reqs
               :let [k         (:key (sinfo ep))
                     vs        (get by-req ep)
                     statuses  (map #(stamp-current-status ep % sinfo (get tbyr ep)) vs)
                     ref-vias  (keep #(when (= :ref (:reason %)) (:via %)) statuses)
                     test-vias (keep #(when (= :test (:reason %)) (:via %)) statuses)
                     entry     (cond
                                 (unsettled-reqs ep)
                                 {:endpoint ep :id k :status :escalated}

                                 (some #(= :changed (:reason %)) statuses)
                                 {:endpoint ep :id k :status :changed}

                                 (seq ref-vias)
                                 (let [via-ep (first (sort compare-endpoints ref-vias))]
                                   {:endpoint ep :id k :status :ref
                                    :via (endpoint-key via-ep) :via-endpoint via-ep})

                                 (seq test-vias)
                                 (let [via-ep (first (sort compare-endpoints test-vias))]
                                   {:endpoint ep :id k :status :test
                                    :via (endpoint-key via-ep) :via-endpoint via-ep})

                                 (empty? vs)
                                 {:endpoint ep :id k :status :added}

                                 (settled-reqs ep)
                                 {:endpoint ep :id k :status :settled})]
               :when entry]
           entry)]
     (vec (sort-by :endpoint compare-endpoints (concat removed-entries req-entries))))))

;; --- stamp generation ------------------------------------------------------

(defn- spell-endpoint
  "Unambiguous medl reference spelling for a spec endpoint `[path & ks]`."
  [[p & ks]]
  (let [doc (a/basename p)]
    (if (seq ks)
      (str "@" doc "/" (str/join "." (map name ks)))
      (str "@" doc "/" doc))))

(defn stamp-entry
  "The `@current` EDN stamp value map `{:digest … :deps {…} :tests {…}}` for
  requirement endpoint `ep` under `sinfo` and optional `req-tests`
  ({test-endpoint test-digest})."
  ([ep sinfo] (stamp-entry ep sinfo nil))
  ([ep sinfo req-tests]
   (let [{:keys [fingerprint deps]} (sinfo ep)
         tests (into {} (for [[t-ep d] req-tests :when (string? d)] [t-ep d]))]
     (cond-> {:digest fingerprint}
       (seq deps)  (assoc :deps (into {} (for [dep deps] [dep (:fingerprint (sinfo dep))])))
       (seq tests) (assoc :tests tests)))))

(defn format-state-map
  "Render a state map `{endpoint value}` as deterministic, diff-friendly EDN
  sorted by endpoint."
  [m]
  (if (empty? m)
    "{}\n"
    (let [fmt-sub (fn [label sub]
                    (let [indent (apply str (repeat (+ 4 (count label)) \space))]
                      (str "\n  " label " {"
                           (str/join (str "\n" indent)
                                     (for [[dk dv] (sort-by key compare-endpoints sub)]
                                       (str (pr-str dk) " " (pr-str dv))))
                           "}")))
          fmt-entry
          (fn [[ep v]]
            (if (and (map? v)
                     (string? (:digest v))
                     (or (not (contains? v :deps)) (valid-deps-map? (:deps v)))
                     (or (not (contains? v :tests)) (valid-deps-map? (:tests v)))
                     (every? #{:digest :deps :tests} (keys v)))
              (let [d     (:digest v)
                    deps  (:deps v)
                    tests (:tests v)]
                (str (pr-str ep) "\n {:digest " (pr-str d)
                     (when (seq deps) (fmt-sub ":deps" deps))
                     (when (seq tests) (fmt-sub ":tests" tests))
                     "}"))
              (str (pr-str ep) "\n " (pr-str v))))]
      (str "{" (str/join "\n\n " (map fmt-entry (sort-by key compare-endpoints m))) "}\n"))))

(defn- state-path-for-spec [sdir spec-path]
  (let [rel (-> spec-path
                (str/replace #"^spec/" "")
                (str/replace #"\.medl$" ""))]
    (str sdir "/" rel ".edn")))

(defn stamp-docs
  "Generate `{state-path edn-source}` containing `@current` EDN stamps for
  every internal requirement in `spec-docs` ({doc-or-path medl-source})."
  ([spec-docs] (stamp-docs spec-docs nil nil default-index-path))
  ([spec-docs external-spec] (stamp-docs spec-docs external-spec nil default-index-path))
  ([spec-docs external-spec index] (stamp-docs spec-docs external-spec index default-index-path))
  ([spec-docs external-spec index index-path]
   (let [sinfo  (spec-info spec-docs)
         tbyr   (when (some? index)
                  (tests-by-req (graph spec-docs index {} (or index-path default-index-path))))
         by-doc (group-by (fn [[ep _]] (first ep))
                          (filter (fn [[ep {:keys [tag]}]]
                                    (and (= :req tag)
                                         (not (external-spec? external-spec (first ep)))))
                                  sinfo))]
     (into {}
           (for [[spec-path entries] (sort-by key by-doc)]
             [(state-path-for-spec "test/state" spec-path)
              (format-state-map (into {} (for [[ep _] entries] [ep (stamp-entry ep sinfo (get tbyr ep))])))])))))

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

;; --- requirements as text (@workflow/req-id, @workflow/req-normative) -------

(def ^:private rfc2119-re
  #"\b(?:MUST NOT|MUST|REQUIRED|SHALL NOT|SHALL|SHOULD NOT|SHOULD|NOT RECOMMENDED|RECOMMENDED|MAY|OPTIONAL)\b")

(defn- plain-text
  "The text of a node outside inline code and comments (@parser/inline-notations)."
  [x]
  (cond (string? x) x
        (and (q/block? x) (#{:code :comment} (q/tag x))) " "
        (q/block? x) (str/join " " (map plain-text (q/children x)))
        :else ""))

(defn- rationale-keywords
  "Each RFC 2119 keyword in the rationale of `tree`, any text outside a `:req`,
  inline code and comments, as [owner keyword]."
  [tree]
  (letfn [(walk-block [owner b]
            (let [owner (or (q/id b) owner)]
              (mapcat (fn [x]
                        (cond (string? x) (map (fn [k] [owner k]) (re-seq rfc2119-re x))
                              (and (q/block? x) (#{:req :code :comment} (q/tag x))) nil
                              (q/block? x) (walk-block owner x)
                              :else nil))
                      (q/children b))))]
    (walk-block nil tree)))

(defn spec-lint
  "Violations of @workflow/req-id, @workflow/req-normative and
  @workflow/rationale-normative in `docs`
  ({doc-or-path medl-source}), each {:req :where :severity :message}."
  [docs]
  (vec
   (for [[k src] (sort-by key docs)
         :let [doc  (a/basename k)
               tree (p/parse src)]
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
              {:req :rationale-normative :where (if owner (qualify doc owner) doc) :severity :warning
               :message (str "rationale uses the keyword " k)}))]
     v)))

(defn- fmt-endpoint [ep]
  (let [p (first ep)]
    (if (and (re-matches #"^spec/[^/]+\.medl$" p) (<= (count ep) 2))
      (fmt-id (endpoint-key ep))
      (pr-str ep))))

(defn- endpoint-where [ep]
  (let [p (first ep)]
    (if (and (re-matches #"^spec/[^/]+\.medl$" p) (<= (count ep) 2))
      (endpoint-key ep)
      (pr-str ep))))

;; --- completeness check (@workflow/check-complete, @workflow/state-complete)

(defn complete-check
  "Violations of @workflow/check-complete across the workspace: traceability,
  spec-lint, state-format, state-complete, and esc-no-stamp.
  Returns [{:req :id :where :severity :message} …]."
  [{:keys [spec index inspections state escalations external-spec index-path]}]
  (let [sinfo (spec-info (or spec {}))
        g     (graph (or spec {}) index (or inspections {}) (or index-path default-index-path) (or escalations {}))
        tvs   (mapv (fn [{:keys [id] :as v}] (assoc v :where id :severity :error))
                    (trace g sinfo (or state {}) external-spec))
        lvs   (spec-lint (or spec {}))
        ovs   (mapv (fn [{:keys [endpoint status via-endpoint]}]
                      (let [w (endpoint-where endpoint)]
                        {:req (if (= :removed status) :state-complete-removed :state-complete)
                         :id w :where w :severity :error
                         :message (str "open as " (name status)
                                       (when via-endpoint (str " via " (fmt-endpoint via-endpoint))))}))
                    (open-reqs (or spec {}) (or state {}) (or escalations {}) external-spec index index-path))]
    (vec (concat tvs lvs ovs))))

;; --- change-level checks (@workflow/check-change*) -------------------------

(defn- state-format-violations
  "Violations of @workflow/state-format in `state-docs` ({path edn-source})."
  [state-docs]
  (vec
   (for [[path src] (sort-by key state-docs)
         :let [res (parse-state-file src)]
         :when (not (:ok? res))]
     {:req :state-format :where path :severity :error :message (:reason res)})))

(defn- stamp-change-violations
  "For an `unfold` or `spec+unfold`, violations of @workflow/unfold-stamp and
  @workflow/unfold-stamp-tests on stamps added or updated between `state-before`
  and `state-after`."
  [spec state-before state-after index-after index-path external-spec]
  (when (and (seq spec) (seq state-after))
    (let [sinfo (spec-info spec)
          reqs  (set (for [[ep {:keys [tag]}] sinfo
                           :when (and (= :req tag)
                                      (not (external-spec? external-spec (first ep))))]
                       ep))
          tbyr  (when (some? index-after)
                  (tests-by-req (graph spec index-after {} (or index-path default-index-path))))
          before-maps (into {} (for [[path src] (or state-before {})
                                     :let [res (parse-state-file src)]
                                     :when (:ok? res)]
                                 [path (:map res)]))
          touched-stamps
          (for [[path src] (sort-by key state-after)
                :let [res (parse-state-file src)]
                :when (:ok? res)
                :let [bmap (get before-maps path {})]
                [ep v] (sort-by key compare-endpoints (:map res))
                :when (not (and (contains? bmap ep) (= (get bmap ep) v)))]
            [ep v])
          bad-current
          (vec (for [[ep v] touched-stamps
                     :when (not (and (reqs ep) (:ok? (stamp-current-status ep v sinfo (get tbyr ep)))))]
                 ep))
          missing-tests
          (vec (for [[ep v] touched-stamps
                     :when (reqs ep)
                     :let [req-tests (get tbyr ep)
                           rec-tests (when (map? v) (:tests v))
                           missing   (sort compare-endpoints
                                           (for [[t-ep _] req-tests
                                                 :when (not (and (map? rec-tests) (contains? rec-tests t-ep)))]
                                             t-ep))]
                     :when (seq missing)]
                 [ep missing]))]
      (cond-> []
        (seq bad-current)
        (conj (violation :unfold-stamp
                         (str "every added or updated stamp must be current: "
                              (str/join " " (map pr-str bad-current)))))
        (seq missing-tests)
        (into (for [[ep missing] missing-tests]
                (assoc (violation :unfold-stamp-tests
                                  (str "stamp must pair every satisfying test under :tests; missing "
                                       (str/join " " (map pr-str missing))))
                       :where (endpoint-where ep))))))))

(defn- escalation-entries
  "Map of {[path key] {:block b :settled? bool}} for every `:escalation` block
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
  "Violations of @workflow/esc-no-stamp in the tree left by a change."
  [spec state-after esc-after index-after index-path external-spec]
  (when (and (seq spec) (seq state-after) (seq esc-after))
    (let [sinfo (spec-info spec)
          g     (graph spec index-after {} (or index-path default-index-path) esc-after)
          vs    (filter #(= :esc-no-stamp (:req %)) (trace g sinfo state-after external-spec))]
      (mapv #(assoc (violation :esc-no-stamp (:message %)) :where (:id %) :severity :error) vs))))

(defn- spec-change-violations
  "Violations of @workflow/check-change-spec when a change touches `spec`."
  [spec index-after inspections-after escalations-after index-path external-spec]
  (when (seq spec)
    (let [g          (graph spec index-after (or inspections-after {}) (or index-path default-index-path) (or escalations-after {}))
          spec-paths (set (for [[k _] spec] (doc-path "spec" k)))
          es         (mapcat q/edges g)
          parents    (group-by :from (filter #(= :refines (:type %)) es))
          reaches?   (fn reach [from target seen]
                       (some (fn [{:keys [to]}]
                               (or (= to target)
                                   (and (not (seen to)) (reach to target (conj seen to)))))
                             (parents from)))
          shown      #(display-id #{} %)
          cycles     (for [r (sort-by shown (keys parents)) :when (reaches? r r #{})]
                       {:req :trace-acyclic :where (shown r) :severity :error
                        :message "this requirement refines itself through a cycle"})
          bad-ep     (for [v (keep (endpoint-checker g external-spec)
                                   (filter #(spec-paths (first (:from %))) es))]
                       (assoc v :where (:id v) :severity :error))]
      (vec (concat (spec-lint spec) cycles bad-ep)))))

(defn- raw-trace-blocks
  "Raw compiled `:test`, `:inspection` and `:escalation` blocks before analysis."
  [index inspections escalations]
  (concat
   (when index (q/blocks (p/parse index) :test))
   (for [[_ src] (sort-by key (or inspections {}))
         b (q/blocks (p/parse src) :inspection)]
     b)
   (for [[_ src] (sort-by key (or escalations {}))
         b (q/blocks (p/parse src) :escalation)]
     b)))

(defn- changed-trace-violations
  "Violations of @workflow/check-change-trace on `:test`, `:inspection` and
  `:escalation` blocks added or modified by a change."
  [spec index-before index-after inspections-before inspections-after
   escalations-before escalations-after index-path external-spec]
  (when (and (seq spec)
             (or (some? index-after) (seq inspections-after) (seq escalations-after)))
    (let [sinfo (spec-info spec)
          g     (graph spec index-after (or inspections-after {}) (or index-path default-index-path) (or escalations-after {}))
          test-eps (set (for [d g, [b e] (map vector (q/blocks d) (q/endpoints d))
                              :when (and (= :test (q/tag b)) (q/id b))]
                          e))
          all-blks (mapcat #(blocks-with-where % test-eps #{:test :inspection :escalation}) g)
          before-counts (frequencies (raw-trace-blocks index-before inspections-before escalations-before))
          touched
          (second
           (reduce (fn [[rem acc] entry]
                     (let [raw (strip-analysis (:block entry))
                           n   (get rem raw 0)]
                       (if (pos? n)
                         [(assoc rem raw (dec n)) acc]
                         [rem (conj acc entry)])))
                   [before-counts []]
                   all-blks))
          touched-eps   (set (keep :endpoint touched))
          es            (mapcat q/edges g)
          from-of       (fn [type] (set (for [e es :when (= type (:type e))] (:from e))))
          sat-from      (from-of :satisfy)
          escs-from     (from-of :escalates)
          touched-tests (filter #(#{:test :inspection} (q/tag (:block %))) touched)
          touched-insps (filter #(= :inspection (q/tag (:block %))) touched)
          touched-escs  (filter #(= :escalation (q/tag (:block %))) touched)
          stale-insps
          (distinct
           (for [{:keys [block where]} touched-insps
                 c (q/child-blocks block)
                 :when (= :satisfy (q/tag c))
                 :let [rs (filter #(= :ref (q/tag %)) (q/child-blocks c))
                       to (when (= 1 (count rs)) (q/resolved (first rs)))]
                 :when (not (and to (:ok? (inspection-current-status c to sinfo))))]
             where))]
      (vec
       (concat
        (for [v (keep (endpoint-checker g external-spec)
                      (filter #(touched-eps (:from %)) es))]
          (assoc v :where (:id v) :severity :error))
        (for [{:keys [endpoint where]} (sort-by :where touched-tests)
              :when (not (and endpoint (sat-from endpoint)))]
          {:req :trace-orphan :where where :severity :error
           :message "this test or inspection satisfies no requirement"})
        (for [{:keys [endpoint where]} (sort-by :where touched-escs)
              :when (not (and endpoint (escs-from endpoint)))]
          {:req :trace-orphan-escalation :where where :severity :error
           :message "this escalation escalates no requirement"})
        (for [where (sort-by key-str q/string-compare stale-insps)]
          {:req :trace-inspection-current :where where :severity :error
           :message "this inspection's :satisfy record is not current"}))))))

(defn- indexed-tests
  "Map of {test-endpoint {:id str :digest str-or-nil :reqs #{req-endpoint …}}}
  for every `:test` block with an `:id` in `index-src`, resolved against `spec`
  at `index-path` (keeping only requirements in `spec` not matching `external-spec`)."
  [spec index-src index-path external-spec]
  (when (and (seq spec) (some? index-src))
    (let [g    (graph spec index-src {} (or index-path default-index-path))
          reqs (set (for [d g, [b ep] (map vector (q/blocks d) (q/endpoints d))
                          :when (and (= :req (q/tag b)) (q/id b)
                                     (not (external-spec? external-spec (first ep))))]
                      ep))
          base (into {}
                     (for [d g, [b ep] (map vector (q/blocks d) (q/endpoints d))
                           :when (and (= :test (q/tag b)) (q/id b))]
                       [ep {:id (name (q/id b))
                            :digest (test-digest b)
                            :reqs #{}}]))]
      (reduce (fn [acc {:keys [type from to]}]
                (if (and (= :satisfy type) (contains? acc from) (reqs to))
                  (update-in acc [from :reqs] conj to)
                  acc))
              base
              (mapcat q/edges g)))))

(defn- names-test?
  "True when `message` names test id string `tid` as a token (not as a
  substring of a longer id)."
  [message tid]
  (boolean
   (re-find (re-pattern (str "(?<![A-Za-z0-9_+-])"
                             (java.util.regex.Pattern/quote tid)
                             "(?![A-Za-z0-9_+-])"))
            (str message))))

(defn- test-change-named-violations
  "Violations of @workflow/test-change-named for a change of kind other than
  `spec` or `spec+unfold`."
  [message refs spec index-before index-after index-path external-spec]
  (when (and (seq spec) (some? index-before) (some? index-after))
    (let [before  (indexed-tests spec index-before index-path external-spec)
          after   (indexed-tests spec index-after index-path external-spec)
          sinfo   (spec-info spec)
          all-eps (into (set (keys before)) (keys after))]
      (vec
       (for [[ep {:keys [id digest reqs]}] (sort-by key compare-endpoints before)
             :let [a        (get after ep)
                   removed? (nil? a)
                   changed? (and a (not= digest (:digest a)))
                   sat-eps  (if removed? reqs (into reqs (:reqs a)))
                   sat-ids  (set (keep #(when-let [k (:key (get sinfo %))] (key-str k)) sat-eps))]
             :when (and (or removed? changed?) (seq sat-ids))
             :let [has-test? (names-test? message id)
                   has-req?  (boolean (some #(names-req? sat-ids %) refs))]
             :when (not (and has-test? has-req?))]
         (let [verb     (if removed? "removed" "changed")
               req-list (str/join ", " (sort (map #(str "@" %) sat-ids)))
               msg      (cond
                          (and (not has-test?) (not has-req?))
                          (str verb " test " id " must be named in the message together with a requirement it satisfies (" req-list ")")
                          (not has-test?)
                          (str verb " test " id " must be named in the message")
                          :else
                          (str verb " test " id " must name a requirement it satisfies (" req-list ")"))]
           {:req :test-change-named :where (display-id all-eps ep) :severity :error :message msg}))))))

(defn check
  "Violations of the workflow's change-level requirements (@workflow/check-change*)
  by one change (commit or pull request).

  `change` is {:message str, :files [{:status s :path p :from p?} …], :reqs
  #{\"doc/id\" …}?, :spec {doc src}?, :index-before str?, :index-after str?,
  :inspections-before {doc src}?, :inspections-after {doc src}?,
  :state-before {path src}?, :state-after {path src}?,
  :escalations-before {doc src}?, :escalations-after {doc src}?,
  :merge? bool}.
  `config` is {:areas … :external-spec […]? :index str?}."
  [{:keys [message files reqs spec index-before index-after
           inspections-before inspections-after
           state-before state-after escalations-before escalations-after merge?]}
   {:keys [areas external-spec index]}]
  (let [named (declared-name message)
        kind  (when (contains? footprints named) named)]
    (cond
      merge? []

      (nil? kind)
      [(assoc (violation :kind-declared
                         (str "the first line must start with one of "
                              (str/join ", " (keys footprints)) ", as `<kind>: <what>` or `<kind>(<scope>): <what>`"))
              :severity :error :where "this change")]

      :else
      (let [allowed (footprints kind)
            touched-areas (set (for [f files
                                     p (distinct (remove nil? [(:from f) (:path f)]))
                                     :let [area (area-of areas p)]
                                     :when area]
                                 area))
            outside (for [f files
                          p (distinct (remove nil? [(:from f) (:path f)]))
                          :let [area (area-of areas p)]
                          :when (if area
                                  (not (allowed area))
                                  (= kind "docs"))]
                      [p area])
            refs       (message-refs message)
            req-set    (or (when (seq reqs) (set reqs))
                           (when (seq spec) (req-ids-of spec))
                           #{})
            spec-vs    (when (touched-areas :spec)
                         (spec-change-violations spec index-after inspections-after escalations-after index external-spec))
            fmt-vs     (when (touched-areas :state)
                         (state-format-violations (or state-after {})))
            stamp-vs   (when (and (touched-areas :state) (#{"unfold" "spec+unfold"} kind))
                         (stamp-change-violations spec state-before state-after index-after index external-spec))
            esc-vs     (when (= kind "unfold")
                         (escalation-transition-violations escalations-before escalations-after))
            no-st-vs   (when (or (touched-areas :state) (touched-areas :escalation))
                         (esc-no-stamp-violations spec state-after escalations-after index-after index external-spec))
            trace-vs   (changed-trace-violations spec index-before index-after
                                                 inspections-before inspections-after
                                                 escalations-before escalations-after
                                                 index external-spec)
            tcn-vs     (when-not (#{"spec" "spec+unfold"} kind)
                         (test-change-named-violations message refs spec index-before index-after index external-spec))
            kind-req   (keyword (str "kind-" (str/replace kind "+" "-")))]
        (mapv #(merge {:severity :error :where "this change"} %)
              (cond-> []
                (seq outside)
                (conj (violation kind-req
                                 (str kind " changes may not touch "
                                      (str/join ", " (for [[p a] outside]
                                                       (str p " (" (if a (name a) "outside any area") ")"))))))

                (and (= kind "fix") (not-any? #(names-req? req-set %) refs))
                (conj (violation :kind-fix-names "a fix must name a requirement it restores, as @doc/id"))

                (and (= kind "fix")
                     (not-any? #(and (#{"A" "M"} (subs (:status %) 0 1))
                                     (= :test (area-of areas (:path %))))
                               files))
                (conj (violation :kind-fix-test "a fix must add or strengthen a test"))

                (seq spec-vs)
                (into spec-vs)

                (seq fmt-vs)
                (into fmt-vs)

                (seq stamp-vs)
                (into stamp-vs)

                (seq esc-vs)
                (into esc-vs)

                (seq no-st-vs)
                (into no-st-vs)

                (seq trace-vs)
                (into trace-vs)

                (seq tcn-vs)
                (into tcn-vs)))))))

;; --- the corpus ------------------------------------------------------------

(def ^:private per-case-files #{"cases.edn" "query.edn" "cli.edn" "lsp.edn" "highlight.edn" "commits.edn" "trace.edn" "open.edn" "fingerprint.edn" "lint.edn" "indexer.edn" "report.edn"})

(defn- data-digest [x]
  (str "sha256:" (sha256-hex (canonical-edn x))))

(defn corpus-tests
  "medl's own corpus, as its @workflow/indexer reads it (`index-text` prints
  it): every test of the conformance corpus under `root`'s `:test` area, as
  [{:id kw :satisfy [doc/id …] :digest str} …]."
  [root areas]
  (let [rootp (.toPath (io/file root))
        rel   #(str/replace (str (.relativize rootp (.toPath %))) "\\" "/")
        all-files (->> (file-seq (io/file root))
                       (filter #(and (.isFile %) (= :test (area-of areas (rel %))))))
        dirs  (group-by #(.getParentFile %) all-files)
        top-dirs (into {} (remove (fn [[d _]] (some dirs (take-while some? (iterate #(.getParentFile %) (.getParentFile d))))) dirs))]
    (vec
     (for [[dir files] (sort-by (comp str key) top-dirs)
           :let [names (set (map #(.getName %) files))
                 dname (.getName dir)
                 case-file (first (filter per-case-files names))]
           t (if case-file
               (let [data   (edn/read-string {:default tagged-literal} (slurp (io/file dir case-file)))
                     cases  (if (map? data) (:cases data) data)
                     shared (when (map? data) (dissoc data :cases))]
                 (for [c cases
                       :let [stripped (dissoc c :satisfy :name)
                             payload  (if (seq shared) [shared stripped] stripped)]]
                   {:id (keyword dname (str (:name c)))
                    :satisfy (vec (:satisfy c))
                    :digest (data-digest payload)}))
               (let [dirp (.toPath dir)
                     rel-in-dir #(str/replace (str (.relativize dirp (.toPath %))) "\\" "/")
                     dir-files (->> (file-seq dir)
                                    (filter #(and (.isFile %) (= :test (area-of areas (rel %))))))
                     payload (into {} (for [f dir-files
                                            :let [p (rel-in-dir f)]
                                            :when (not= "satisfy.edn" p)]
                                        [p (slurp f)]))]
                 [{:id (keyword dname)
                   :satisfy (if (names "satisfy.edn")
                              (vec (edn/read-string (slurp (io/file dir "satisfy.edn"))))
                              [])
                   :digest (data-digest payload)}]))]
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

(defn- parse-name-status [out]
  (for [line (str/split-lines out)
        :when (seq line)
        :let [[status a b] (str/split line #"\t")]]
    (if b {:status status :from a :path b} {:status status :path a})))

(defn staged-files
  "The staged changes as check-ready file maps, renames detected."
  []
  (parse-name-status (git "diff" "--cached" "--name-status" "-M")))

(defn diff-files
  "Files changed between `base` and `head` (\":\" for staged index)."
  [base head]
  (if (= head ":")
    (staged-files)
    (parse-name-status (git "diff" "--name-status" "-M" base head))))

(defn docs-now
  "The files of `area` in the working tree, as {rel-path source}."
  [root areas area]
  (let [rootp (.toPath (io/file root))]
    (into {} (for [f (file-seq (io/file root))
                   :when (.isFile f)
                   :let [rel (str/replace (str (.relativize rootp (.toPath f))) "\\" "/")]
                   :when (= area (area-of areas rel))]
               [rel (slurp f)]))))

(defn docs-at
  "The files of `area` at git revision `rev` (\":\" for the index), as
  {rel-path source}; {} when `rev` is nil."
  [rev areas area]
  (if (nil? rev)
    {}
    (let [paths (if (= rev ":")
                  (git "ls-files")
                  (git "ls-tree" "-r" "--name-only" rev))]
      (into {} (for [path (str/split-lines paths)
                     :when (= area (area-of areas path))]
                 [path (git "show" (str (if (= rev ":") "" rev) ":" path))])))))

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

(defn- project []
  (let [cwd    (.getCanonicalPath (io/file (or sh/*sh-dir* ".")))
        root   (if (.exists (io/file cwd "workflow.edn"))
                 cwd
                 (str/trim (git "rev-parse" "--show-toplevel")))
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

(defn- delete-tree! [^java.io.File f]
  (when (.exists f)
    (when (.isDirectory f)
      (doseq [c (.listFiles f)] (delete-tree! c)))
    (.delete f)))

(defn- indexer-at
  "Run the project's @workflow/indexer at git revision `rev` (\":\" for working
  tree, nil for empty before-tree)."
  [{:keys [root indexer] :as proj} rev]
  (when indexer
    (cond
      (nil? rev) ""
      (= rev ":") (run-indexer proj)
      :else
      (let [tmp (.toFile (java.nio.file.Files/createTempDirectory "medl-rev" (make-array java.nio.file.attribute.FileAttribute 0)))
            env (dissoc (into {} (System/getenv)) "GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE")]
        (try
          ;; the archive goes to tar as bytes, not through a shell, and tar
          ;; extracts where it runs: a path in a command line breaks on
          ;; Windows, where the shell eats its backslashes and tar reads its
          ;; drive as a remote host
          (let [{:keys [exit out err]} (sh/sh "git" "archive" rev :dir root :out-enc :bytes)
                _ (when-not (zero? exit)
                    (throw (ex-info (str "git archive " rev ": " err) {})))
                {:keys [exit err]} (sh/sh "tar" "-xf" "-" :in out :dir (.getPath tmp))]
            (when-not (zero? exit)
              (throw (ex-info (str "tar of git archive " rev ": " err) {})))
            (sh/sh "git" "init" "-q" :dir (.getPath tmp) :env env)
            (let [{:keys [exit out err]} (sh/sh "sh" "-c" indexer :dir (.getPath tmp) :env env)]
              (when-not (zero? exit)
                (throw (ex-info (str "the indexer `" indexer "` exited with " exit ": " (str/trim err)) {})))
              out))
          (finally (delete-tree! tmp)))))))

(defn- run-change-check
  "Check one change from `base` (nil on initial commit) to `head` (\":\" for
  staged index) with description `message`."
  [root config base head message merge? prefix]
  (let [areas   (:areas config)
        proj    (assoc config :root root :index (or (:index config) default-index-path))
        files   (vec (diff-files base head))
        touched (set (for [f files
                           p (distinct (remove nil? [(:from f) (:path f)]))
                           :let [a (area-of areas p)]
                           :when a]
                       a))
        spec    (docs-at head areas :spec)
        index-after  (when (or (touched :test) (touched :state) (touched :escalation))
                       (indexer-at proj head))
        index-before (if (touched :test)
                       (indexer-at proj base)
                       index-after)
        vs      (check {:message message
                        :files   files
                        :reqs    (req-ids-of spec)
                        :spec    spec
                        :index-before index-before
                        :index-after  index-after
                        :inspections-before (docs-at base areas :inspection)
                        :inspections-after  (docs-at head areas :inspection)
                        :state-before (docs-at base areas :state)
                        :state-after  (docs-at head areas :state)
                        :escalations-before (docs-at base areas :escalation)
                        :escalations-after  (docs-at head areas :escalation)
                        :merge?  merge?}
                       config)]
    (binding [*out* *err*]
      (doseq [v vs]
        (println (str prefix (report-line v)))))
    (if (some #(= :error (:severity %)) vs) 1 0)))

(defn check-commit
  "The commit-msg hook: check the message in `msg-file` against the staged
  changes (@workflow/check-change*). Returns an exit code; prints each violation."
  [msg-file]
  (let [root   (str/trim (git "rev-parse" "--show-toplevel"))
        config (read-config root)]
    (if-not config
      0
      (run-change-check root config (head-rev) ":" (strip-comments (slurp msg-file)) (merging?) "commit-msg: "))))

(defn check-change-cmd
  "Check a commit or PR change range (@workflow/check-change*):
  `bb check-change [--base <rev>] [--head <rev>] [--message <str> | --message-file <path>]`."
  [& args]
  (let [opts    (loop [xs args, m {}]
                  (if-let [k (first xs)]
                    (recur (nnext xs) (assoc m k (second xs)))
                    m))
        root    (str/trim (git "rev-parse" "--show-toplevel"))
        config  (read-config root)]
    (if-not config
      0
      (let [head    (or (get opts "--head") ":")
            base    (or (get opts "--base") (head-rev))
            message (cond
                      (get opts "--message")      (get opts "--message")
                      (get opts "--message-file") (strip-comments (slurp (get opts "--message-file")))
                      (not= head ":")             (git "log" "-1" "--format=%B" head)
                      :else                       "")]
        (run-change-check root config base head message (and (= head ":") (merging?)) "check-change: ")))))

;; --- commands --------------------------------------------------------------

(defn impl-test-plan
  "Which implementation tests a change to `paths` must run
  (@workflow/impl-test-run)."
  [paths impl-tests]
  (let [touched (filter (fn [[glob _]] (some #(re-find (glob->regex glob) %) paths)) impl-tests)]
    {:run      (vec (distinct (keep second touched)))
     :untested (vec (distinct (map first (remove second touched))))}))

(defn- project-graph
  "The @workflow/relation-graph of the project in the working tree."
  [{:keys [root areas index] :as proj}]
  (graph (docs-now root areas :spec)
         (run-indexer proj)
         (docs-now root areas :inspection)
         index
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
  "Report @workflow/traceability, @workflow/state-format and @workflow/esc-no-stamp
  violations, all errors, and the errors and warnings of `spec-lint`, one line
  each (@workflow/check-report); exit 1 when there is an error."
  [& args]
  (let [{:keys [root areas external-spec] :as proj} (project)
        spec  (docs-now root areas :spec)
        state (docs-now root areas :state)
        vs    (trace (project-graph proj) (spec-info spec) state external-spec)
        lint  (spec-lint spec)
        all   (into (mapv (fn [{:keys [id] :as v}] (assoc v :where id :severity :error)) vs) lint)]
    (if (some #{"--edn"} args)
      (prn all)
      (doseq [v all] (println (report-line v))))
    (if (some #(= :error (:severity %)) all) 1 0)))

(defn check-complete-cmd
  "Run the workspace completeness gate (@workflow/check-complete): traceability,
  spec-lint, state-format, state-complete and esc-no-stamp. Exit 1 on error."
  [& args]
  (let [{:keys [root areas external-spec index] :as proj} (project)
        all (complete-check {:spec          (docs-now root areas :spec)
                             :index         (run-indexer proj)
                             :inspections   (docs-now root areas :inspection)
                             :state         (docs-now root areas :state)
                             :escalations   (docs-now root areas :escalation)
                             :external-spec external-spec
                             :index-path    index})]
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
                               (when-not (zero? exit)
                                 (println (report-line {:req :impl-test-run :where "this change"
                                                        :message (str "`" cmd "` exited with " exit)})))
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
  (let [{:keys [root areas external-spec index] :as proj} (project)
        spec  (docs-now root areas :spec)
        state (docs-now root areas :state)
        escs  (docs-now root areas :escalation)
        idx   (run-indexer proj)
        open  (open-reqs spec state escs external-spec idx index)]
    (if (some #{"--edn"} args)
      (prn open)
      (do (println (str "open: " (count open)))
          (doseq [{:keys [endpoint status via-endpoint]} open]
            (println (str "  " (name status) "  " (fmt-endpoint endpoint)
                          (when via-endpoint (str "  via " (fmt-endpoint via-endpoint))))))))
    0))

(defn- state-dir [areas]
  (if-let [pat (first (:state areas))]
    (let [pre (first (str/split pat #"[\*\?]"))
          i   (str/last-index-of pre "/")]
      (if i (subs pre 0 i) "."))
    "test/state"))

(defn- write-state-file! [root rel-path m]
  (let [f (io/file root rel-path)]
    (if (empty? m)
      (when (.exists f) (.delete f))
      (do (io/make-parents f)
          (spit f (format-state-map m))))))

(defn- parse-stamp-target
  "Resolve a CLI target string (`@doc/id`, `doc/id`, or an EDN endpoint vector
  like `[\"spec/a/foo.medl\" :r]`) against `by-k` ({key-str [ep …]}).
  Returns {:ep ep} when it names a current requirement, {:remove-ep ep} when it
  is an endpoint vector not in the spec, or {:remove-key key-str} when it is a
  name not in the spec."
  [arg by-k]
  (let [s (str/trim arg)]
    (if (str/starts-with? s "[")
      (let [ep (edn/read-string s)]
        (when-not (endpoint-vector? ep)
          (throw (ex-info (str "invalid endpoint vector: " arg) {})))
        {:ep-exact ep})
      (let [k   (str/replace s #"^@" "")
            eps (get by-k k)]
        (cond
          (> (count eps) 1)
          (throw (ex-info (str "ambiguous requirement " arg "; pass its endpoint vector instead: "
                               (str/join ", " (map pr-str eps))) {}))
          (= 1 (count eps))
          {:ep-exact (first eps)}
          :else
          {:remove-key k})))))

(defn stamp-cmd
  "Write or update `@current` EDN stamps in the `state` area:
  - `bb stamp --all` stamps every requirement without an unsettled escalation
    (and removes stamps for removed requirements).
  - `bb stamp @doc/id ...` (or endpoint vectors) stamps only the named
    requirements (or removes a stale stamp if no longer in the spec).
  - `bb stamp --inspection @doc/id` prints a ready-to-paste `[:satisfy …]`
    child for an inspection."
  [& args]
  (let [{:keys [root areas external-spec index] :as proj} (project)
        spec  (docs-now root areas :spec)
        state (docs-now root areas :state)
        escs  (docs-now root areas :escalation)
        sinfo (spec-info spec)
        sdir  (state-dir areas)
        reqs  (set (for [[ep {:keys [tag]}] sinfo
                         :when (and (= :req tag)
                                    (not (external-spec? external-spec (first ep))))]
                     ep))
        by-k  (group-by #(key-str (:key (sinfo %))) reqs)]
    (cond
      (= "--inspection" (first args))
      (do (doseq [a (rest args)
                  :let [{:keys [ep-exact]} (parse-stamp-target a by-k)]]
            (if (and ep-exact (reqs ep-exact))
              (println (format-inspection-satisfy ep-exact sinfo))
              (throw (ex-info (str "no requirement " a) {}))))
          0)

      (= "--all" (first args))
      (let [idx       (run-indexer proj)
            tbyr      (when (some? idx) (tests-by-req (graph spec idx {} index escs)))
            escalated (set (keep #(when (= :escalated (:status %)) (:endpoint %))
                                 (open-reqs spec state escs external-spec idx index)))
            by-file   (group-by #(state-path-for-spec sdir (first %))
                                (remove escalated reqs))
            all-paths (into (set (keys state)) (keys by-file))]
        (doseq [path (sort all-paths)
                :let [eps (get by-file path)]]
          (write-state-file! root path
                             (into {} (for [ep eps] [ep (stamp-entry ep sinfo (get tbyr ep))]))))
        0)

      (seq args)
      (let [idx      (run-indexer proj)
            tbyr     (when (some? idx) (tests-by-req (graph spec idx {} index escs)))
            existing (into {} (for [[path src] state
                                    :let [res (parse-state-file src)]]
                                (if (:ok? res)
                                  [path (:map res)]
                                  (throw (ex-info (str "malformed state file " path ": " (:reason res)) {})))))
            {:keys [files dirty]}
            (reduce (fn [acc arg]
                      (let [{:keys [ep-exact remove-key]} (parse-stamp-target arg by-k)]
                        (cond
                          (and ep-exact (reqs ep-exact))
                          (let [target-path (state-path-for-spec sdir (first ep-exact))]
                            (-> acc
                                (assoc-in [:files target-path ep-exact] (stamp-entry ep-exact sinfo (get tbyr ep-exact)))
                                (update :dirty conj target-path)))

                          ep-exact
                          (reduce (fn [acc [path m]]
                                    (if (contains? m ep-exact)
                                      (-> acc
                                          (update-in [:files path] dissoc ep-exact)
                                          (update :dirty conj path))
                                      acc))
                                  acc (:files acc))

                          :else
                          (reduce (fn [acc [path m]]
                                    (let [drop-ks (filter #(= remove-key (key-str (endpoint-key %))) (keys m))]
                                      (if (seq drop-ks)
                                        (-> acc
                                            (update-in [:files path] #(apply dissoc % drop-ks))
                                            (update :dirty conj path))
                                        acc)))
                                  acc (:files acc)))))
                    {:files existing :dirty #{}}
                    args)]
        (doseq [path (sort dirty)]
          (write-state-file! root path (get files path)))
        0)

      :else
      (do (binding [*out* *err*]
            (println "usage: bb stamp --all | bb stamp @doc/id ... | bb stamp --inspection @doc/id ..."))
          1))))
