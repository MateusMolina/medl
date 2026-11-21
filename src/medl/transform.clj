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

(def default-modes
  "tag → configuration, the HTML backend's defaults. `:*` configures a custom
  tag with no entry of its own; `:eq` selects display equations with an `:id`.
  Keys: `:mode`, `:label`, `:counter` (whose counter to share) and `:prefixed`."
  {:sec      {:mode :hierarchical}
   :figure   {:mode :counter :label "Figure"}
   :table    {:mode :counter :label "Table"}
   :def      {:mode :counter :label "Definition"}
   :eq       {:mode :counter :label "Eq."}
   :thm      {:mode :counter :label "Theorem"}
   :prop     {:mode :counter :label "Proposition"}
   :lem      {:mode :counter :label "Lemma"}
   :cor      {:mode :counter :label "Corollary"}
   :exm      {:mode :counter :label "Example"}
   :exr      {:mode :counter :label "Exercise"}
   :rem      {:mode :counter :label "Remark"}
   :proof    {:mode :none :label "Proof"}
   :footnote {:mode :counter :prefixed false}
   :*        {:mode :counter}})

(def structural-tags
  "Tags of document structure, prose and metadata: never numbered by the `:*`
  fallback."
  #{:doc :sec :p :b :i :s :list :item :row :cell :quote :cite :link :ref :def
    :code :code-block :figure :table :caption :diagram :result :eval :comment
    :error :book :part :refs :render-modes})

(defn doc-modes
  "The configuration a document declares in its first `[:render-modes [tag
  {config}] …]` block, as tag → config; nil when it declares none."
  [tree]
  (when-let [block (first (q/blocks tree #(= :render-modes (q/tag %))))]
    (into {} (for [b (q/children block) :when (q/block? b)]
               [(q/tag b) (q/attr b)]))))

(defn configure
  "Merge each tag's config in `overrides` (tag → config, in order) over `base`'s
  configuration for that tag, the `:*` fallback for a tag `base` lacks
  (@render/mode-config)."
  [base & overrides]
  (reduce (fn [m over]
            (reduce-kv (fn [m tag cfg] (assoc m tag (merge (get m tag (get m :*)) cfg))) m over))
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

(defn- resolve-modes
  "The configuration for every tag present in `tree`: its own entry, or for a
  custom tag the `:*` fallback."
  [tree modes]
  (let [fallback (get modes :* {:mode :counter})]
    (into (dissoc modes :*)
          (for [tag (into #{} (map q/tag) (q/blocks tree))
                :when (not (or (structural-tags tag) (contains? modes tag)))]
            [tag fallback]))))

(defn- eq-block? [b]
  (and (= :code-block (q/tag b)) (= :math (:lang (q/attr b))) (some? (q/id b))))

(defn- config-key
  "The tag a block is configured under: `:eq` for a numbered display equation."
  [modes b]
  (let [t (q/tag b)]
    (if (and (= :code-block t) (eq-block? b) (contains? modes :eq)) :eq t)))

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
         modes    (resolve-modes tree modes)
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
                             (let [k    (config-key modes b)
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

(defn env-labels
  "tag → label from a tag → config map, for a backend that names a block the
  pass did not number."
  [modes]
  (into {} (for [[tag cfg] modes
                 :when (and (not (#{:* :eq} tag)) (:label cfg))]
             [tag (:label cfg)])))
