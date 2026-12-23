;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.query
  "Accessors over the plain-EDN medl documents medl.parser emits (spec:
  @block/block): every block is `[tag & children]`, and a reference is already
  a `[:ref target]` block, so nothing here re-parses `@`; it only walks the
  result. Blocks, ids, heads, text, order and the endpoints where analysis
  resolved the references (@analysis/endpoint)."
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
  "The @analysis/id|pl of a block: the first child of each of its `:id`
  children when it is a keyword without a namespace, in order."
  [x]
  (vec (for [c (child-blocks x)
             :when (and (= :id (first c)) (keyword? (second c)) (nil? (namespace (second c))))]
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
;; blocks
;; ---------------------------------------------------------------------------

(defn blocks
  "The @block/blocks-of `t`, each before the blocks in its own content,
  siblings in order. With `k`, a keyword, only those of that tag."
  ([t] (filter block? (tree-seq block? child-blocks t)))
  ([t k] (filter #(= k (tag %)) (blocks t))))

(defn normalized
  "Normalize a compiled @block/block before digesting (@analysis/normal-form):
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


;; ---------------------------------------------------------------------------
;; endpoints (@analysis/endpoint)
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
  or its whole chain when every run does, with `[:tag t]`, `t` its tag, after it
  when a block of another tag has that chain; `[p]` for the document itself."
  [doc]
  (let [p      (path doc)
        chains (id-chains doc)
        by-end (group-by peek (remove nil? chains))
        tags   (mapv first (blocks doc))
        ;; {chain #{tag …}} of the chains several blocks have
        shared (reduce (fn [m [c t]] (update m c (fnil conj #{}) t)) {}
                       (remove (comp nil? first) (map vector chains tags)))]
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
                (cond-> (into [p] run)
                  (< 1 (count (get shared chain))) (conj [:tag (nth tags i)])))))
          chains))))
