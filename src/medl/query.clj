;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.query
  "Read-only queries over a compiled medl tree.

  The input is the pure-EDN document tree that medl.parser emits: every block is
  `[tag attrs? & children]`, and a reference is already a `[:ref target]` node
  (`target` a keyword, or a vector of keywords). So query never re-parses `@` —
  the parser stays the single source of truth for what a reference is; this
  namespace only *walks* the result.

  Two views over the same tree:
   - blocks/ids/refs — what exists and what points where;
   - edges/to/from   — the graph, where **any block carrying `:from`/`:to` is an
                       edge typed by its tag** (`:rel` is just the un-typed
                       default; `:satisfy`, `:act`, … are edges too).

  It shares its `blocks`/selector primitive with the numbering pass in
  medl.transform, and is the tree-oriented companion to the position-aware
  medl.analyze (which the language server uses)."
  (:refer-clojure :exclude [to])
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; block accessors
;; ---------------------------------------------------------------------------

(defn block? [x] (and (vector? x) (keyword? (first x))))
(defn tag    [x] (when (block? x) (first x)))
(defn attr   [x] (if (and (block? x) (map? (second x))) (second x) {}))
(defn children [x] (when (block? x) (if (map? (second x)) (drop 2 x) (rest x))))
(defn id     [x] (:id (attr x)))

(defn head
  "A block's head (@tree/head): its child of tag `:h`, or nil."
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
  one. What a component that only needs a label reads (@tree/head)."
  [x]
  (some-> (head x) text str/trim not-empty))

(defn classes
  "The block's @classes: its tag, then the keys of its attributes whose value is
  `true`."
  [x]
  (when (block? x)
    (distinct (cons (tag x) (for [[k v] (attr x) :when (true? v)] k)))))

(defn has-class
  "A selector for `blocks`: matches a block whose tag is `k` or whose attribute
  `k` is `true` — `(blocks tree (has-class :ref))` finds `[:ref …]` and
  `[:sec {.ref}]` alike."
  [k]
  (fn [b] (boolean (some #{k} (classes b)))))

;; ---------------------------------------------------------------------------
;; selection
;; ---------------------------------------------------------------------------

(defn- matcher
  "A keyword selects the blocks of that class (@query/classes); a function, the
  blocks it holds true for."
  [t] (if (fn? t) t (has-class t)))

(defn blocks
  "`tree` and every block in its content at any depth, each before the blocks in
  it, siblings in order (@query/query-blocks). With `t`, a keyword, only the
  blocks of that class (@query/query-blocks-class), or with a predicate only those
  it holds for; with
  `opts` `{:where k-or-pred}` also require attr key `k` to be truthy (or the pred
  to hold)."
  ([tree] (filter block? (tree-seq block? children tree)))
  ([tree t] (filter (matcher t) (blocks tree)))
  ([tree t {:keys [where]}]
   (let [wf (cond (nil? where)     any?
                  (fn? where)      where
                  (keyword? where) #(get (attr %) where)
                  :else            any?)
         mf (matcher t)]
     (filter #(and (mf %) (wf %)) (blocks tree)))))

(defn by-id
  "The first block in `tree` whose `:id` is `the-id`, or nil."
  [tree the-id]
  (first (filter #(= the-id (id %)) (blocks tree))))

;; ---------------------------------------------------------------------------
;; references
;; ---------------------------------------------------------------------------

(defn- ref->targets
  "The targets of a reference: its keyword children, in order (@tree/ref-shape)."
  [ref-node]
  (filterv keyword? (children ref-node)))

(defn refs
  "Every `[:ref …]` node within `node` (deep)."
  [node]
  (blocks node #(= :ref (tag %))))

(defn ref-targets
  "Targets of the references that belong to `node` directly: refs in its attribute
  map and its immediate `[:ref …]` children — not refs buried in nested blocks."
  [node]
  (let [ref? (fn [x] (and (vector? x) (= :ref (first x))))
        here (concat (filter ref? (vals (attr node)))
                     (filter ref? (children node)))]
    (into [] (mapcat ref->targets) here)))

(defn refs-to
  "Blocks in `tree` that directly reference `target`."
  [tree target]
  (filter #(some #{target} (ref-targets %)) (blocks tree)))

(defn dangling
  "Same-document ref targets in `tree` that resolve to no `:id`. Namespaced
  (cross-document) targets are out of scope here — use medl.analyze / the LSP,
  which see the whole workspace."
  [tree]
  (let [ids (into #{} (keep id) (blocks tree))]
    (into [] (comp (mapcat ref->targets)
                   (filter #(and (keyword? %) (nil? (namespace %)) (not (ids %))))
                   (distinct))
          (refs tree))))

;; ---------------------------------------------------------------------------
;; the graph (@query/relations)
;; ---------------------------------------------------------------------------

(defn value-targets
  "The targets an attribute value names (@query/value-targets): those of the
  reference it is, or of each reference among the items of the vector it is.
  Any other value names nothing (@tree/ref-only)."
  [v]
  (cond
    (and (vector? v) (= :ref (first v))) (ref->targets v)
    (vector? v) (into [] (mapcat #(when (and (vector? %) (= :ref (first %))) (ref->targets %))) v)
    :else       []))

(defn edges
  "The relation graph of `tree` (@query/edge), as the set of `{:from k :to k
  :type kw}` (@query/query-edges): a block with both `:from` and `:to` links each of their
  targets, typed by its tag (@query/edge-block), and a block with an `:id`
  links that id to the targets of each of its attributes, typed by the key
  (@query/edge-attribute). Nothing else links anything (@query/edge-only)."
  [tree]
  (set
   (for [b (blocks tree)
        :let [a (attr b)]
        e (concat
           (when (and (contains? a :from) (contains? a :to))
             (for [f (value-targets (:from a)), t (value-targets (:to a))]
               {:from f :to t :type (tag b)}))
           (when-let [i (:id a)]
             (for [[k v] a, t (value-targets v)]
               {:from i :to t :type k})))]
    e)))

(defn to
  "Ids with an edge pointing AT `target`, optionally filtered by edge `type*`."
  ([tree target] (to tree target nil))
  ([tree target type*]
   (into [] (comp (filter #(and (= target (:to %)) (or (nil? type*) (= type* (:type %)))))
                  (map :from) (distinct))
         (edges tree))))

(defn from
  "Ids that `source` has an edge pointing to, optionally filtered by `type*`."
  ([tree source] (from tree source nil))
  ([tree source type*]
   (into [] (comp (filter #(and (= source (:from %)) (or (nil? type*) (= type* (:type %)))))
                  (map :to) (distinct))
         (edges tree))))

(defn edge?
  "True when an edge links `:from` → `:to` (optionally of `:type`) in `tree`."
  [tree {:keys [from to type]}]
  (boolean (some #(and (= from (:from %)) (= to (:to %))
                       (or (nil? type) (= type (:type %))))
                 (edges tree))))
