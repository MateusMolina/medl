;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.query
  "Read-only queries over medl documents (spec: @query).

  The input is the plain-EDN document medl.parser emits: every block is
  `[tag & children]`, and a reference is already a `[:ref target]` block. So
  query never re-parses `@`; it only walks the result.

  Two views over a document:
   - blocks — what exists (@query/queries);
   - edges  — the relation graph (@query/relations), whose endpoints are where
              analysis resolved the references (@analysis/resolved-mark)."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; block accessors
;; ---------------------------------------------------------------------------

(defn block? [x] (and (vector? x) (keyword? (first x))))
(defn tag    [x] (when (block? x) (first x)))
(defn children [x] (when (block? x) (rest x)))

(defn child-blocks
  "The children of `x` that are blocks, in order."
  [x]
  (filter block? (children x)))

(defn ids
  "The @analysis/id|pl of a block: the keyword of each of its `[:id k]`
  children, in order."
  [x]
  (vec (for [c (child-blocks x)
             :when (and (= :id (first c)) (= 2 (count c)) (keyword? (second c)) (nil? (namespace (second c))))]
         (second c))))

(defn id
  "A block's first @analysis/id, or nil."
  [x]
  (first (ids x)))

(defn path
  "The path a document carries in its first child `[:path p]` (@analysis/workspace)."
  [doc]
  (let [c (second doc)]
    (when (and (block? c) (= :path (first c))) (second c))))

(defn head
  "A block's first head (@parser/head): its child of tag `:h`, or nil."
  [x]
  (some #(when (= :h (tag %)) %) (children x)))

(defn text
  "The plain text of a node: its strings and those of the content blocks in
  it, in order; comments are not text."
  [x]
  (cond (string? x) x
        (and (block? x) (not= :comment (tag x))) (apply str (map text (children x)))
        :else ""))

(defn head-text
  "A block's head as plain text, trimmed; nil when it has no head or an empty
  one."
  [x]
  (some-> (head x) text str/trim not-empty))

;; ---------------------------------------------------------------------------
;; order (@analysis/sequence-order, @analysis/string-order)
;; ---------------------------------------------------------------------------

(defn sequence-compare
  "@analysis/sequence-order of `a` and `b`, their items compared by `cmp`: as
  their first items that differ, a sequence before those it begins."
  ([a b] (sequence-compare compare a b))
  ([cmp a b]
   (loop [[x & xs :as as] (seq a) [y & ys :as bs] (seq b)]
     (cond (and (empty? as) (empty? bs)) 0
           (empty? as) -1
           (empty? bs) 1
           :else (let [c (cmp x y)] (if (zero? c) (recur xs ys) c))))))

(defn- code-points [s]
  (loop [i 0, out []]
    (if (< i (count s))
      (let [c #?(:clj (.codePointAt ^String s (int i)) :cljs (.codePointAt s i))]
        (recur (+ i (if (> c 0xFFFF) 2 1)) (conj out c)))
      out)))

(defn string-compare
  "@analysis/string-order: by Unicode code point, not by UTF-16 unit, so a
  character beyond U+FFFF comes after every one below it."
  [a b]
  (sequence-compare compare (code-points a) (code-points b)))

;; ---------------------------------------------------------------------------
;; selection
;; ---------------------------------------------------------------------------

(defn blocks
  "The @block/blocks-of `t`, each before the blocks in its own content,
  siblings in order (@query/query-blocks). With `k`, a keyword, only those of
  that tag (@query/query-blocks-tag)."
  ([t] (filter block? (tree-seq block? child-blocks t)))
  ([t k] (filter #(= k (tag %)) (blocks t))))

(defn normalized
  "Normalize a compiled @block/block before digesting (@workflow/fingerprint-normalize):
  drops a document's leading `[:path …]`, recursively normalizes child blocks,
  and in blocks other than `:code` and `:code-block` merges adjacent strings,
  collapses whitespace runs to a single ASCII space, omits blank string
  children, trims leading whitespace from a leading string child, and trims
  trailing whitespace from a trailing string child."
  [b]
  (if-not (block? b)
    b
    (let [tag  (first b)
          raw  (if (and (= :doc tag) (block? (second b)) (= :path (first (second b))))
                 (drop 2 b)
                 (rest b))
          kids (map normalized raw)]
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

(defn refs
  "Every `[:ref …]` among the blocks of `node`."
  [node]
  (blocks node :ref))

;; ---------------------------------------------------------------------------
;; the graph (@query/relations)
;; ---------------------------------------------------------------------------

(defn- ends-with? [chain run]
  (and (>= (count chain) (count run)) (= run (subvec chain (- (count chain) (count run))))))

(defn id-chains
  "For each of the @block/blocks-of `doc`, in the order of `blocks`, its
  @analysis/id-chain, or nil when it has no id: the first ids of the blocks
  enclosing it that have one, outermost first, then its own first id."
  [doc]
  (let [out (volatile! [])]
    ((fn walk [b chain]
       (let [k      (id b)
             chain' (if k (conj chain k) chain)]
         (vswap! out conj (when k chain'))
         (doseq [c (child-blocks b)] (walk c chain'))))
     doc [])
    @out))

(defn endpoints
  "For each of the @block/blocks-of `doc`, in the order of `blocks`, its
  @analysis/endpoint, or nil when it has no id: `[p & ks]`, `ks` the shortest
  final run of its id chain that ends the id chain of no other block of `doc`,
  or its whole chain when every run does; `[p]` for the document itself."
  [doc]
  (let [p      (path doc)
        chains (id-chains doc)
        by-end (group-by peek (remove nil? chains))]
    (vec (map-indexed
          (fn [i chain]
            (cond
              (zero? i) [p]
              (nil? chain) nil
              :else
              (let [others (remove #(identical? % chain) (get by-end (peek chain)))
                    run    (or (first (for [n (range 1 (inc (count chain)))
                                            :let [run (subvec chain (- (count chain) n))]
                                            :when (not-any? #(ends-with? % run) others)]
                                        run))
                               chain)]
                (into [p] run))))
          chains))))

(defn resolved
  "The @analysis/endpoint a reference's `[:resolved …]` mark names, or nil."
  [r]
  (some #(when (= :resolved (tag %)) (vec (rest %))) (children r)))

(defn linking-refs
  "The references a child block links through (@query/edge-child): those among
  its children or among those of a reference group among them, when its
  children hold no string; nil when they hold a string or no reference. The
  text a group holds cuts no edge."
  [c]
  (let [kids   (children c)
        groups (filter #(= :refs (tag %)) kids)
        rs     (filter #(= :ref (tag %)) (concat kids (mapcat children groups)))]
    (when (and (seq rs) (not-any? string? kids))
      rs)))

(defn links?
  "Does the child `c` of a block with an id link (@query/edge-child)? A head
  and a reference group link nothing themselves."
  [c]
  (and (block? c) (not (#{:h :refs} (tag c)))))

(defn edges
  "The relation graph of `doc`, a document of a resolved workspace
  (@query/edge), as the set of `{:from e :to e :type kw}`, the endpoints of
  the blocks each edge links: each block with an id links, for each child
  block other than a head or a reference group that holds references and no
  text, to the block each of those references resolves to, typed by the
  child's tag (@query/edge-child). Nothing else links anything
  (@query/edge-only). The workflow's tools read the relation graph this way;
  queries read edges block by block (medl.queries)."
  [doc]
  (set
   (for [[b from] (map vector (blocks doc) (endpoints doc))
         :when (id b)
         c (child-blocks b)
         :when (links? c)
         r (linking-refs c)
         :let [to (resolved r)]
         :when to]
     {:from from :to to :type (tag c)})))
