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
;; selection
;; ---------------------------------------------------------------------------

(defn blocks
  "The @block/blocks-of `t`, each before the blocks in its own content,
  siblings in order (@query/query-blocks). With `k`, a keyword, only those of
  that tag (@query/query-blocks-tag)."
  ([t] (filter block? (tree-seq block? child-blocks t)))
  ([t k] (filter #(= k (tag %)) (blocks t))))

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

(defn endpoint
  "The @analysis/endpoint of a block of the document `doc` (see `endpoints`)."
  [doc b]
  (let [bs (vec (blocks doc))]
    (some (fn [[x e]] (when (identical? x b) e)) (map vector bs (endpoints doc)))))

(defn resolved
  "The @analysis/endpoint a reference's `[:resolved …]` mark names, or nil."
  [r]
  (some #(when (= :resolved (tag %)) (vec (rest %))) (children r)))

(defn- linking-refs
  "The references a child block links through (@query/edge-child): those in its
  content or in that of a reference group in it, when that content holds no
  string; nil when it holds a string or no reference."
  [c]
  (let [content (filter #(or (string? %) (block? %)) (children c))
        groups  (filter #(= :refs (tag %)) content)
        inner   (mapcat (fn [g] (filter #(or (string? %) (block? %)) (children g))) groups)
        all     (concat content inner)
        rs      (filter #(= :ref (tag %)) all)]
    (when (and (seq rs) (not-any? string? all))
      rs)))

(defn edges
  "The relation graph of `doc`, a document of a resolved workspace
  (@query/edge), as the set of `{:from e :to e :type kw}` (@query/query-edges):
  each block with an id links, for each child block other than a head or a
  reference group that holds references and no text, its endpoint to the
  endpoint each of those references resolves to, typed by the child's tag
  (@query/edge-child). Nothing else links anything (@query/edge-only)."
  [doc]
  (set
   (for [[b from] (map vector (blocks doc) (endpoints doc))
         :when (id b)
         c (child-blocks b)
         :when (not (#{:h :refs} (tag c)))
         r (linking-refs c)
         :let [to (resolved r)]
         :when to]
     {:from from :to to :type (tag c)})))
