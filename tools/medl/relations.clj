;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.relations
  "The relation graph of a resolved workspace (@workflow/relation-graph), which
  the workflow's tools read and nothing else does: the set of
  @workflow/edge[:pl] its documents state. Project tooling, not part of the
  specification's implementation."
  (:require [medl.query :as q]))

(defn refs
  "Every `[:ref …]` among the blocks of `node`."
  [node]
  (q/blocks node :ref))

(defn resolved
  "The @analysis/endpoint a reference's `[:resolved …]` mark names, or nil."
  [r]
  (some #(when (= :resolved (q/tag %)) (vec (rest %))) (q/children r)))

(defn linking-refs
  "The references a child block links through (@workflow/relation-graph):
  those among its children or among those of a reference group among them,
  when its children hold no string; nil when they hold a string or no
  reference. The text a group holds cuts no edge."
  [c]
  (let [kids   (q/children c)
        groups (filter #(= :refs (q/tag %)) kids)
        rs     (filter #(= :ref (q/tag %)) (concat kids (mapcat q/children groups)))]
    (when (and (seq rs) (not-any? string? kids))
      rs)))

(defn links?
  "Does the child `c` of a block with an id link (@workflow/relation-graph)? A
  head and a reference group link nothing themselves."
  [c]
  (and (q/block? c) (not (#{:h :refs} (q/tag c)))))

(defn edges
  "The relation graph of `doc`, a document of a resolved workspace
  (@workflow/relation-graph), as the set of `{:from e :to e :type kw}`, the
  endpoints of the blocks each @workflow/edge links: each block with an id
  links, for each child block other than a head or a reference group that
  holds references and no text, to the block each of those references
  resolves to, typed by the child's tag. Nothing else links anything."
  [doc]
  (set
   (for [[b from] (map vector (q/blocks doc) (q/endpoints doc))
         :when (q/id b)
         c (q/child-blocks b)
         :when (links? c)
         r (linking-refs c)
         :let [to (resolved r)]
         :when to]
     {:from from :to to :type (q/tag c)})))
