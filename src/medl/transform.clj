;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.transform
  "Format-agnostic tree→tree passes over a compiled medl tree.

  A pass takes the EDN tree and returns a new EDN tree, so every render backend
  reuses it for free and it composes with everything downstream. Numbering,
  cross-reference labels, and tables of contents live here because a *number* is
  data, not style — styling stays a per-backend concern (see medl.render).

  Shares its block/selector primitive with medl.query."
  (:require [medl.query :as q]))

(defn number
  "Stamp a sequential `:num` (and, if given, `:kind`) onto every block matching
  `sel`'s `:tag` (a keyword or predicate). With `:scope <tag>` the counter resets
  under each ancestor block of that tag — e.g. figures numbered fresh per section.
  Returns a new tree; blocks that gain a number gain an attribute map.

      (number tree {:tag :figure :label \"Figure\" :scope :sec})
      ;; [:figure {:id :f}] → [:figure {:id :f :num 3 :kind \"Figure\"}]"
  [tree {:keys [tag label scope]}]
  (let [match? (if (fn? tag) tag #(= tag (q/tag %)))]
    (letfn [(step [node counter]
              (if (q/block? node)
                (let [c        (if (and scope (= scope (first node))) (atom 0) counter)
                      had-map? (map? (second node))
                      num?     (match? node)
                      attrs    (cond-> (q/attr node)
                                 num?             (assoc :num (swap! c inc))
                                 (and num? label) (assoc :kind label))
                      kids     (mapv #(step % c) (q/children node))]
                  (if (or had-map? num?)
                    (into [(first node) attrs] kids)
                    (into [(first node)] kids)))
                node))]
      (step tree (atom 0)))))
