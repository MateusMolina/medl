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
  "Every @analysis/reference that @block/lies-in `x`, data included: one walk."
  [x]
  (let [out (volatile! (transient []))]
    ((fn walk [x]
       (cond (q/block? x) (do (when (and (= :ref (first x)) (= 1 (count (filter keyword? (rest x)))))
                                (vswap! out conj! x))
                              (run! walk (rest x)))
             (map? x)     (run! (fn [[k v]] (walk k) (walk v)) x)
             (coll? x)    (run! walk x)))
     x)
    (persistent! @out)))

(defn- doc-blocks
  "The blocks of `doc`, document `d` of a resolved workspace, in the order
  `medl.query/blocks` gives: {:at [d n] :b :pn :anc :scope :endpoint}, `:pn`
  its number in `info`, the `doc-info` of the document before resolution, nil
  for a block resolution added: a block's children past its
  `:medl.analyze/own`."
  [d doc info]
  (let [out (volatile! (transient [])) rn (volatile! 0) pn (volatile! 0)]
    ((fn walk [b anc scope added?]
       (let [at  [d @rn]
             n   (when-not added? @pn)
             own (get (meta b) ::a/own (count (rest b)))]
         (vswap! rn inc)
         (when n (vswap! pn inc))
         (vswap! out conj! {:at at :b b :pn n :anc anc :scope (or scope at)
                            :endpoint (when n (:endpoint (nth (:blocks info) n)))})
         (let [anc'   (conj anc at)
               scope' (if (seq (q/ids b)) at (or scope at))]
           (dorun (map-indexed (fn [i c] (when (q/block? c) (walk c anc' scope' (or added? (>= i own)))))
                               (rest b))))))
     doc [] nil false)
    (persistent! @out)))

(defn- index
  "What answering reads of `docs`, a resolved workspace: each block's place,
  value, ancestors, @analysis/scope and @analysis/endpoint, the places each
  endpoint names, the @query/edge|pl block by block, and the places some
  reference resolves to. `docs` is what `medl.analyze/resolve-workspace`
  gives, carrying the `doc-info`|s resolution read: none is read again."
  [docs]
  (let [infos  (or (::a/infos (meta docs))
                   (throw (ex-info "medl.queries: not a workspace medl.analyze/resolve-workspace gave" {})))
        per    (mapv (fn [d doc] (doc-blocks d doc (nth infos d))) (range) docs)
        blocks (into [] cat per)
        by-at  (fn [[d n]] (nth (nth per d) n))   ; places are dense: no map to build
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
     :referenced (into #{} (comp (mapcat all-refs) (mapcat to)) docs)}))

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

(declare select)

(defn- select-all
  "The places among `cands` that every selector of `ss` selects, each reading
  only what those before it left; `universe` itself when `ss` is empty."
  [ix universe cands ss]
  (reduce (fn [cs s] (if (empty? cs) (reduced cs) (select ix universe cs s))) cands ss))

(defn- select
  "The places among `cands`, a subset of `universe`, that selector `s`
  selects; what `s` reads of other blocks, it reads of all of `universe`."
  [ix universe cands s]
  (let [[t & xs] s
        all  (fn [ss] (select-all ix universe universe ss))
        keep (fn [pred] (set (filter pred cands)))
        b-of #(:b ((:by-at ix) %))]
    (case t
      :tag        (keep #(= (first xs) (first (b-of %))))
      :has        (keep #(some (fn [c] (= c (first xs))) (rest (b-of %))))
      :in         (let [outer (all xs)] (keep #(some outer (:anc ((:by-at ix) %)))))
      :edge-out   (let [other (all (rest xs))] (keep #(some other (get-in ix [:out % (first xs)]))))
      :edge-in    (let [other (all (rest xs))] (keep #(some other (get-in ix [:in % (first xs)]))))
      :referenced (keep (:referenced ix))
      :ref        (keep (set (get (:named ix) (q/resolved s))))
      :not        (let [out (select-all ix universe cands xs)] (keep #(not (out %))))
      :or         (apply set/union (map #(select ix universe cands %) xs)))))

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
  [ix place at]
  (let [{:keys [pn endpoint]} ((:by-at ix) at)]
    [:ref (a/block-spelling (:infos ix) place (nth (:infos ix) (first at)) pn)
     (into [:resolved] endpoint)]))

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

(defn- key-value
  "What the place `at` is ordered by for the pull key `k`: the place its
  `[:ref]` or `[:scope]` cell names, or the sort items of its cell; nil when
  its cell is empty (@query/order-keys)."
  [ix place k at]
  (if (#{[:ref] [:scope]} k)
    (let [{:keys [endpoint scope]} ((:by-at ix) at)]
      (if (= [:ref] k) (when endpoint at) scope))
    (not-empty (sort-items (cell ix place at k)))))

(defn- key-compare
  "Compare two values of `key-value` for the pull key `k`, `desc` reversing
  all but the empty cells, which come last (@query/order-keys)."
  [ix k desc va vb]
  (cond (and (nil? va) (nil? vb)) 0
        (nil? va) 1
        (nil? vb) -1
        :else (cond-> (if (#{[:ref] [:scope]} k) (workspace-order ix va vb) (q/sequence-compare item-compare va vb))
                desc -)))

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
            place  {:info (nth (:infos ix) (first at)) :enc (mapv #(:pn ((:by-at ix) %)) (rseq (conj anc at)))}
            chosen (select-all ix universe universe sel)                         ; @query/select
            keys   (mapv #(if (and (q/block? %) (= :desc (first %))) [(second %) true] [% false]) orders)
            ;; each row's values, once: a comparison only reads them
            valued (for [at chosen] [at (mapv (fn [[k]] (key-value ix place k at)) keys)])
            cmp    (fn [[x vx] [y vy]]
                     (or (some (fn [[[k desc] a b]] (let [c (key-compare ix k desc a b)] (when-not (zero? c) c)))
                               (map vector keys vx vy))
                         (workspace-order ix x y)))
            rows   (cond->> (map first (sort cmp valued)) limit (take limit))       ; @query/limit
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
