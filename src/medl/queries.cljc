;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.queries
  "The query pass (@query): every `[:query …]` block of a resolved workspace
  answered in place.

  A query reads the @analysis/resolved-workspace as analysis gives it, never
  the result of another query, so the pass is one walk: index the blocks of
  every document, answer each query block over that index, and give each its
  children back after the ones it has (@query/queried-place).

  A block of the workspace is named by its place, `[d n]`: the index of its
  document and its number in the order `medl.query/blocks` gives, the
  document 0, as `medl.analyze` numbers them."
  (:require [clojure.set :as set]
            [medl.analyze :as a]
            [medl.query :as q]))

;; ---------------------------------------------------------------------------
;; the index
;; ---------------------------------------------------------------------------

(defn- all-refs
  "Every @analysis/reference that @block/lies-in `x`, data included."
  [x]
  (cond (q/block? x) (cond-> (mapcat all-refs (rest x))
                       (and (= :ref (first x)) (= 1 (count (filter keyword? (rest x))))) (conj x))
        (map? x)     (mapcat all-refs (concat (keys x) (vals x)))
        (coll? x)    (mapcat all-refs x)
        :else        nil))

(defn- index
  "What answering reads of `docs`, a resolved workspace: each block's place,
  value, ancestors, @analysis/scope and @analysis/endpoint, the places each
  endpoint names, the @query/edge|pl block by block, and the places some
  reference resolves to."
  [docs]
  (let [infos  (a/indexed (mapv #(a/doc-info (q/path %) %) docs))
        blocks (vec (for [[d doc] (map-indexed vector docs)
                          :let [info (nth infos d)]
                          [n b] (map-indexed vector (q/blocks doc))
                          :let [r (nth (:blocks info) n)]]
                      {:at [d n] :b b :anc (mapv #(vector d %) (:anc r)) :scope [d (:scope r)]
                       :endpoint (:endpoint r)}))
        by-at  (into {} (map (juxt :at identity)) blocks)
        named  (reduce (fn [m {:keys [at endpoint]}] (if endpoint (update m endpoint (fnil conj []) at) m)) {} blocks)
        to     (fn [r] (get named (q/resolved r)))
        edges  (for [{:keys [at b]} blocks
                     :when (q/id b)
                     c (q/child-blocks b)
                     :when (q/links? c)
                     r (q/linking-refs c)
                     target (to r)]
                 [at (first c) target])]
    {:infos infos :docs docs :blocks blocks :by-at by-at :named named
     :out (reduce (fn [m [from t target]] (update-in m [from t] (fnil conj #{}) target)) {} edges)
     :in  (reduce (fn [m [from t target]] (update-in m [target t] (fnil conj #{}) from)) {} edges)
     :referenced (set (mapcat to (mapcat all-refs docs)))}))

;; ---------------------------------------------------------------------------
;; well-formed (@query/well-formed)
;; ---------------------------------------------------------------------------

(def ^:private clause-tags #{:select :pull :order :limit :expect})

(defn- reference? [x] (and (q/block? x) (= :ref (first x)) (= 1 (count (filter keyword? (rest x))))))

(defn- selector?
  "Is `x` written as a row of @query/selectors says?"
  [x]
  (let [[t & xs] (when (q/block? x) x)]
    (case t
      nil         false
      :tag        (and (= 1 (count xs)) (keyword? (first xs)))
      :has        (= 1 (count xs))
      (:in :not :or) (and (seq xs) (every? selector? xs))
      (:edge-out :edge-in) (and (keyword? (first xs)) (every? selector? (rest xs)))
      :referenced (empty? xs)
      :ref        (reference? x)
      false)))

(defn- pull-key? [x]
  (or (keyword? x) (contains? #{[:ref] [:scope] [:block]} x)))

(defn- clauses
  "{tag [clause …]} of a query block."
  [b]
  (group-by first (filter #(clause-tags (q/tag %)) (q/children b))))

(defn- well-formed? [b]
  (let [cs (clauses b)
        one (fn [t] (first (get cs t)))
        [_ & sel] (one :select)]
    (and (= 1 (count (get cs :select)))
         (every? #(<= (count (get cs %)) 1) [:pull :order :limit :expect])
         (seq sel) (every? selector? sel)
         (if-let [[_ & ks] (one :pull)] (and (seq ks) (every? pull-key? ks)) true)
         (if-let [[_ & os] (one :order)]
           (and (seq os) (every? #(or (pull-key? %)
                                      (and (q/block? %) (= :desc (first %)) (= 2 (count %)) (pull-key? (second %))))
                                 os))
           true)
         (if-let [l (one :limit)] (and (= 2 (count l)) (integer? (second l)) (<= 0 (second l))) true)
         (if-let [e (one :expect)] (= [:expect :empty] e) true))))

;; ---------------------------------------------------------------------------
;; selection (@query/select)
;; ---------------------------------------------------------------------------

(defn- select
  "The places among `universe` that selector `s` selects."
  [ix universe s]
  (let [[t & xs] s
        all  (fn [ss] (if (seq ss) (apply set/intersection (map #(select ix universe %) ss)) universe))
        keep (fn [pred] (set (filter pred universe)))
        b-of #(:b ((:by-at ix) %))]
    (case t
      :tag        (keep #(= (first xs) (first (b-of %))))
      :has        (keep #(some (fn [c] (= c (first xs))) (rest (b-of %))))
      :in         (let [outer (all xs)] (keep #(some outer (:anc ((:by-at ix) %)))))
      :edge-out   (let [other (all (rest xs))] (keep #(some other (get-in ix [:out % (first xs)]))))
      :edge-in    (let [other (all (rest xs))] (keep #(some other (get-in ix [:in % (first xs)]))))
      :referenced (keep (:referenced ix))
      :ref        (keep (set (get (:named ix) (q/resolved s))))
      :not        (let [out (all xs)] (keep #(not (out %))))
      :or         (apply set/union (map #(select ix universe %) xs)))))

;; ---------------------------------------------------------------------------
;; cells (@query/cell) and order (@query/order-default, @query/order-keys)
;; ---------------------------------------------------------------------------

(defn- strip
  "`x` without the parser's metadata at any depth: a copy in a @query/result
  was written by no characters of its own (@cli/analyze)."
  [x]
  (let [x (cond (map? x) (into {} (map (fn [[k v]] [(strip k) (strip v)])) x)
                (vector? x) (mapv strip x)
                (set? x) (set (map strip x))
                (seq? x) (apply list (map strip x))
                :else x)]
    (if #?(:clj (instance? clojure.lang.IObj x) :cljs (satisfies? IWithMeta x)) (with-meta x nil) x)))

(defn- block-ref
  "The @query/block-ref of the block at `at`, from `place` in the query's
  document."
  [ix place [d n]]
  (let [info (nth (:infos ix) d)]
    [:ref (a/block-spelling (:infos ix) place info n)
     (into [:resolved] (:endpoint (nth (:blocks info) n)))]))

(defn- cell
  "The @query/cell of the block at `at` for the pull key `k`."
  [ix place at k]
  (let [{:keys [b scope endpoint]} ((:by-at ix) at)]
    (cond
      (= [:ref] k)   (if endpoint [:cell (block-ref ix place at)] [:cell])
      (= [:scope] k) [:cell (block-ref ix place scope)]
      (= [:block] k) [:cell (strip b)]
      :else          (into [:cell] (strip (mapcat rest (filter #(= k (q/tag %)) (q/children b))))))))

(defn- workspace-order
  "@query/workspace-order of two places."
  [ix [d1 n1] [d2 n2]]
  (let [c (q/string-compare (q/path (nth (:docs ix) d1)) (q/path (nth (:docs ix) d2)))]
    (if (zero? c) (compare n1 n2) c)))

(defn- sort-items
  "@query/sort-items of a cell: the strings, keywords and numbers among the
  children of its blocks, in its document order."
  [c]
  (filter #(or (string? %) (keyword? %) (number? %))
          (mapcat rest (q/blocks c))))

(defn- item-compare
  "@query/sort-item-order."
  [x y]
  (let [s #(if (keyword? %) (subs (str %) 1) %)]
    (cond (and (number? x) (number? y)) (compare x y)
          (number? x) -1
          (number? y) 1
          :else (q/string-compare (s x) (s y)))))

(defn- key-compare
  "Compare two places by their cells for the pull key `k`, `desc` reversing
  all but the empty cells, which come last (@query/order-keys)."
  [ix place k desc a b]
  (let [ref?  (#{[:ref] [:scope]} k)
        value (fn [at]
                (if ref?
                  (let [{:keys [endpoint scope]} ((:by-at ix) at)]
                    (if (= [:ref] k) (when endpoint at) scope))
                  (not-empty (sort-items (cell ix place at k)))))
        va (value a) vb (value b)]
    (cond (and (nil? va) (nil? vb)) 0
          (nil? va) 1
          (nil? vb) -1
          :else (cond-> (if ref? (workspace-order ix va vb) (q/sequence-compare item-compare va vb))
                  desc -))))

;; ---------------------------------------------------------------------------
;; answering a query block
;; ---------------------------------------------------------------------------

(defn- key-name [k] (if (keyword? k) (subs (str k) 1) (name (first k))))

(defn- answer
  "The children the query pass adds to the query block at `at`
  (@query/results, @query/expectations)."
  [ix universe at]
  (let [{:keys [b anc]} ((:by-at ix) at)]
    (if-not (well-formed? b)
      [[:report :error :malformed-query]]                                          ; @query/malformed
      (let [cs     (clauses b)
            [_ & sel] (first (:select cs))
            pulls  (rest (first (:pull cs)))
            orders (rest (first (:order cs)))
            limit  (second (first (:limit cs)))
            place  {:info (nth (:infos ix) (first at)) :enc (mapv second (rseq (conj anc at)))}
            chosen (reduce set/intersection (map #(select ix universe %) sel))   ; @query/select
            cmp    (fn [x y]
                     (or (some #(let [[k desc] (if (and (q/block? %) (= :desc (first %))) [(second %) true] [% false])
                                      c (key-compare ix place k desc x y)]
                                  (when-not (zero? c) c))
                               orders)
                         (workspace-order ix x y)))
            rows   (cond->> (sort cmp chosen) limit (take limit))                    ; @query/limit
            result (if (seq pulls)
                     [:result (into [:table (into [:row [:header]] (map #(vector :cell (key-name %)) pulls))]
                                    (for [r rows] (into [:row] (map #(cell ix place r %) pulls))))]
                     [:result (into [:list] (for [r rows] (into [:item] (rest (cell ix place r [:ref])))))])]
        (cond-> [result]
          (and (= [:expect :empty] (first (:expect cs))) (seq rows))
          (conj [:report :error :expect :empty]))))))                               ; @query/expect-empty

(defn adds
  "{[d n] [child …]}: the children the query pass adds to each query block of
  `docs`, a resolved workspace. With `hidden`, a set of document indices, the
  blocks of those documents are never selected, though their queries are
  answered (@cli/query-run)."
  ([docs] (adds docs #{}))
  ([docs hidden]
   (let [ix       (index docs)
         universe (set (for [{:keys [at]} (:blocks ix) :when (not (hidden (first at)))] at))]
     (into {} (for [{:keys [at b]} (:blocks ix) :when (= :query (first b))]
                [at (answer ix universe at)])))))

(defn- give-back
  "`doc`, document `d`, with the children of `adds` after the ones each block
  has, walked in the order `medl.query/blocks` numbers its blocks."
  [adds d doc]
  (let [cnt (volatile! 0)]
    ((fn walk [b]
       (let [n    @cnt
             _    (vswap! cnt inc)
             kids (mapv #(if (q/block? %) (walk %) %) (rest b))]
         (with-meta (into (into [(first b)] kids) (get adds [d n])) (meta b))))
     doc)))

(defn queried-workspace
  "The @query/queried-workspace of `docs`, a resolved workspace: the same
  documents, each query block holding what the query pass adds to it
  (@query/queried-only)."
  [docs]
  (let [as (adds docs)]
    (if (empty? as) (vec docs) (vec (map-indexed #(give-back as %1 %2) docs)))))

(defn outside-results
  "The blocks of `x` that lie in no @query/result, each before the blocks in it."
  [x]
  (tree-seq q/block? #(remove (fn [c] (= :result (q/tag c))) (q/child-blocks %)) x))

;; ---------------------------------------------------------------------------
;; the language server's diagnostics (@lsp/lsp-diagnostics)
;; ---------------------------------------------------------------------------

(def ^:private cache (atom nil))

(defn- report-message [[_ _ k & data]]
  (case k
    :malformed-query "malformed query: it needs one :select of selectors, and at most one :pull, :order, :limit and :expect"
    :expect (str "a query expected to be " (name (first data)) " selects blocks")
    (str (name k) (when (seq data) (str " " (pr-str (vec data)))))))

(defn diagnostics
  "The diagnostics of the reports the query pass adds to the query blocks of
  the document `idx`, in the language server's `workspace`: each at the start
  of its query block. Queries are answered once for each workspace value, and
  not at all when no document holds one."
  [idx workspace]
  (let [[w by-uri] @cache
        by-uri (if (identical? w workspace)
                 by-uri
                 (let [entries (mapcat val workspace)
                       found   (if (some #(:queries? (:index %)) entries)
                                 (let [docs (mapv (fn [{:keys [uri index]}]
                                                    (with-meta (into [:doc [:path uri]] (rest (:tree index))) (meta (:tree index))))
                                                  entries)
                                       res  (a/resolve-workspace docs)
                                       bs   (vec (map #(vec (q/blocks %)) res))]
                                   (reduce (fn [m [[d n] cs]]
                                             (update m (q/path (nth res d)) (fnil into [])
                                                     (for [c cs :when (= :report (first c))]
                                                       {:range (a/start-of (:medl.parser/range (meta (get-in bs [d n]))))
                                                        :severity (if (= :warning (second c)) 2 1) :source "medl"
                                                        :message (report-message c)})))
                                           {} (adds res)))
                                 {})]
                   (reset! cache [workspace found])
                   found))]
    (get by-uri (:uri idx) [])))
