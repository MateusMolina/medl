;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.transform
  "The render-mode pass (spec: @render/modes): format-agnostic numbering on the
  tree, so every backend shows the same numbers. A number is data, not style.

  A render mode names how one family of blocks of a tag is numbered:

    :hierarchical  its position among siblings of the same tag, after its
                   ancestors' of that tag: [2 1 3]
    :counter       one flat counter per tag, or per shared `:counter`: [4]
    :none          no number

  Every mode stamps the configured `:label`. What a number and its label look
  like is each backend's business."
  (:require [medl.query :as q]))

;; ---------------------------------------------------------------------------
;; configuration
;; ---------------------------------------------------------------------------

(defn doc-modes
  "The configuration a document declares in its `[:render-modes [tag {config}]
  …]` blocks, as [tag config] pairs in document order, each to merge in turn
  (@render/mode-config)."
  [tree]
  (for [block (q/blocks tree #(= :render-modes (q/tag %)))
        b     (q/children block)
        :when (q/block? b)]
    [(q/tag b) (q/attr b)]))

(defn configure
  "Merge each tag's config in `overrides` (each a tag → config map or a seq of
  [tag config] pairs, in order) over `base`'s configuration for that tag
  (@render/mode-config)."
  [base & overrides]
  (reduce (fn [m over]
            (reduce (fn [m [tag cfg]] (assoc m tag (merge (get m tag) cfg))) m over))
          base overrides))

(defn- strip-render-modes
  "The tree without its `[:render-modes …]` blocks (@render/mode-config)."
  [node]
  (if (q/block? node)
    (let [kids (into [] (comp (remove #(= :render-modes (q/tag %))) (map strip-render-modes))
                     (q/children node))]
      (if (map? (second node))
        (into [(first node) (second node)] kids)
        (into [(first node)] kids)))
    node))

;; ---------------------------------------------------------------------------
;; the pass
;; ---------------------------------------------------------------------------

(defn apply-modes
  "Stamp `:num` and `:label` on the blocks `modes` (tag → config) numbers
  (@render/mode-stamp) and remove the `[:render-modes …]` blocks. A `:prefix`
  option, a vector of integers, goes before every number but those of a tag
  configured `:prefixed false` (@render/mode-prefix)."
  ([tree modes] (apply-modes tree modes {}))
  ([tree modes {:keys [prefix]}]
   (let [tree     (strip-render-modes tree)
         counters (atom {})
         stamp    (fn [attrs cfg num]
                    (cond-> attrs
                      num          (assoc :num (if (and prefix (not (false? (:prefixed cfg))))
                                                 (into (vec prefix) num)
                                                 num))
                      (:label cfg) (assoc :label (:label cfg))))]
     (letfn [(step [node trails]
               ;; `trails`: tag → the hierarchical number of the nearest ancestor
               ;; of that tag; siblings of one parent are counted afresh
               (let [seen (atom {})]
                 (letfn [(one [b]
                           (if-not (q/block? b)
                             b
                             (let [k    (q/tag b)
                                   cfg  (get modes k)
                                   mode (:mode cfg)
                                   num  (case mode
                                          :hierarchical (conj (get trails k []) ((swap! seen update k (fnil inc 0)) k))
                                          :counter      (let [c (or (:counter cfg) k)]
                                                          [((swap! counters update c (fnil inc 0)) c)])
                                          nil)
                                   trails' (if (= mode :hierarchical) (assoc trails k num) trails)
                                   attrs (if cfg (stamp (q/attr b) cfg num) (q/attr b))
                                   kids  (step b trails')]
                               (if (or (map? (second b)) (seq attrs))
                                 (into [(first b) attrs] kids)
                                 (into [(first b)] kids)))))]
                   (mapv one (q/children node)))))]
       (let [kids (step tree {})]
         (if (map? (second tree))
           (into [(first tree) (second tree)] kids)
           (into [(first tree)] kids)))))))
