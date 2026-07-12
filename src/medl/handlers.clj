;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.handlers
  "Pluggable, render-time content handlers.

  A handler turns a fenced code block written in a *handled language* — e.g.
  ```mermaid — into rendered output, reusing the same source-and-`:result` cell
  pattern medl.eval uses for `:eval`:

    replace  a handled block with **no** `:id`  → the block becomes its result
    cell     a handled block **with** an `:id`  → the source is kept and a
             refreshed `[:result {:for id} …]` sibling is spliced after it

  Unlike medl.eval this is a pure tree→tree transform (no sandbox, no host
  context), so it runs everywhere — including `bb medl render`.

  It is open for extension: register a language with a `defmethod`, e.g.

      (defmethod medl.handlers/handle :plantuml [block] …)

  A few defaults ship; **mermaid** is one. A handler returns a neutral
  `[:diagram {:kind …} source]` block that each render backend knows how to emit
  (the HTML backend renders mermaid client-side, the same CDN approach it already
  uses for MathJax)."
  (:require [medl.query :as q]))

(defmulti handle
  "Return the result node for a handled code `block`, or nil to leave it
  untouched. Dispatches on the code block's `:lang`, so handlers are registered
  per fenced language."
  (fn [block] (when (= :code-block (q/tag block)) (:lang (q/attr block)))))

(defmethod handle :default [_] nil)

(defn- source [block] (apply str (q/children block)))

;; ── shipped defaults ───────────────────────────────────────────────────────

(defmethod handle :mermaid [block]
  [:diagram {:kind :mermaid} (source block)])

;; ── the pass ───────────────────────────────────────────────────────────────

(defn handled?
  "True when a block has a registered handler."
  [x]
  (and (vector? x) (keyword? (first x)) (some? (handle x))))

(defn- result-for? [x id]
  (and (vector? x) (= :result (first x)) (= id (:for (second x)))))

(defn- splice-results
  "Walk an already-processed child seq; after each *cell* handled block (one with
  an `:id`) splice or refresh its `[:result {:for id} …]` sibling."
  [children]
  (loop [cs (seq children), out []]
    (if (empty? cs)
      out
      (let [c (first cs)]
        (if (and (handled? c) (q/id c))
          (let [id   (q/id c)
                res  [:result {:for id} (handle c)]
                tail (if (result-for? (second cs) id) (nnext cs) (next cs))]
            (recur tail (conj out c res)))
          (recur (next cs) (conj out c)))))))

(defn- process [node]
  (if (and (vector? node) (keyword? (first node)))
    (let [attrs (when (map? (second node)) (second node))]
      (if (and (handled? node) (not (:id attrs)))
        ;; replace-mode: the block becomes its result
        (handle node)
        (let [body (if attrs (drop 2 node) (rest node))
              kids (splice-results (mapv process body))]
          (into (if attrs [(first node) attrs] [(first node)]) kids))))
    node))

(defn apply-handlers
  "Run the registered content handlers over `tree`, splicing results per the
  cell/replace rule. Returns a new tree; a tree with no handled block is
  unchanged."
  [tree]
  (process tree))
