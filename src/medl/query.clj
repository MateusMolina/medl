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
  (:refer-clojure :exclude [to]))

;; ---------------------------------------------------------------------------
;; block accessors
;; ---------------------------------------------------------------------------

(defn block? [x] (and (vector? x) (keyword? (first x))))
(defn tag    [x] (when (block? x) (first x)))
(defn attr   [x] (if (and (block? x) (map? (second x))) (second x) {}))
(defn children [x] (when (block? x) (if (map? (second x)) (drop 2 x) (rest x))))
(defn id     [x] (:id (attr x)))

(defn classes
  "The block's classes: its tag first, then its `:class` keywords. The tag is a
  class without being written into the tree (@disc010/iss-classes)."
  [x]
  (when (block? x)
    (let [c (:class (attr x))]
      (distinct (cons (tag x) (cond (keyword? c) [c] (coll? c) c :else nil))))))

(defn has-class
  "A selector for `blocks`: matches a block whose tag is `k` or whose `:class`
  holds `k` — `(blocks tree (has-class :ref))` finds `[:ref …]` and
  `[:sec {.ref}]` alike."
  [k]
  (fn [b] (boolean (some #{k} (classes b)))))

;; ---------------------------------------------------------------------------
;; selection
;; ---------------------------------------------------------------------------

(defn- matcher [t] (if (fn? t) t (fn [b] (= t (tag b)))))

(defn blocks
  "Depth-first seq of every block in `tree` (the tree itself included when it is a
  block). With `t` (a tag keyword or a predicate) keep only matching blocks; with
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
  "The target keywords of a single `[:ref … target]` node (target may be one
  keyword or a vector of them)."
  [ref-node]
  (let [t (last ref-node)] (if (vector? t) (vec t) [t])))

(defn refs
  "Every `[:ref …]` node within `node` (deep)."
  [node]
  (blocks node :ref))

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
;; the graph — any block with :from/:to is an edge typed by its tag
;; ---------------------------------------------------------------------------

(def default-endpoints
  "The attribute keys that name an edge's endpoints, by default." {:from :from :to :to})

(defn- endpoint-ids
  "The keyword ids an endpoint attribute value denotes: a ref `[:ref k]` /
  `[:ref [k…]]`, a bare keyword, or a vector of keywords."
  [v]
  (cond
    (and (vector? v) (= :ref (first v))) (ref->targets v)
    (keyword? v) [v]
    (vector? v)  (vec v)
    :else        []))

(defn edges
  "Seq of `{:from k :to k :type tag :attrs m :block b}` for every block that
  declares both endpoints. `endpoints` maps a tag to its endpoint keys, e.g.
  `{:act {:from :in :to :out}}`; tags absent from it use `default-endpoints`.
  Multi-target endpoints fan out to one edge per (from, to) pair."
  ([tree] (edges tree {}))
  ([tree endpoints]
   (for [b (blocks tree)
         :let [a (attr b)
               {fk :from tk :to} (get endpoints (tag b) default-endpoints)]
         :when (and (contains? a fk) (contains? a tk))
         f  (endpoint-ids (get a fk))
         to (endpoint-ids (get a tk))]
     {:from f :to to :type (tag b) :attrs a :block b})))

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
