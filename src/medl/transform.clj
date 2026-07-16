;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.transform
  "Format-agnostic tree→tree passes over a compiled medl tree.

  A pass takes the EDN tree and returns a new EDN tree, so every render backend
  reuses it for free and it composes with everything downstream. Numbering,
  cross-reference labels, and tables of contents live here because a *number* is
  data, not style — styling stays a per-backend concern (see medl.render).

  The passes are driven by **render modes** (spec: @render/modes): a mode names
  the numbering policy for one block family (`:hierarchical`, `:counter`,
  `:none`), and `apply-modes` compiles a tag→mode map into the numbering passes
  below. What a stamped `:num`/`:kind` *looks like* stays each backend's
  business.

  Shares its block/selector primitive with medl.query."
  (:require [clojure.string :as str]
            [medl.query :as q]))

;; ---------------------------------------------------------------------------
;; numbering passes
;; ---------------------------------------------------------------------------

(defn- tag-matcher
  "The block predicate a numbering `:tag` selector denotes: a keyword matches
  that tag, a set matches any of its tags, a fn is used as-is."
  [tag]
  (cond (set? tag) #(contains? tag (q/tag %))
        (fn? tag)  tag
        :else      #(= tag (q/tag %))))

(defn number
  "Stamp a sequential `:num` (and a `:kind` label) onto every block matching
  `:tag` (a keyword, a set of keywords, or a predicate). Options:

    :label   one `:kind` for every match — or
    :labels  a tag→label map, for when several tags share the one counter
             ({:thm \"Theorem\" :prop \"Proposition\"}, LaTeX-style)
    :scope   reset the counter under each ancestor block of that tag —
             e.g. figures numbered fresh per section
    :prefix  prepended to every number (`:prefix \"3.\"` → :num \"3.1\"), so a
             book stamps chapter-scoped numbers; without it :num stays an int

  Returns a new tree; blocks that gain a number gain an attribute map.

      (number tree {:tag :figure :label \"Figure\" :scope :sec})
      ;; [:figure {:id :f}] → [:figure {:id :f :num 3 :kind \"Figure\"}]"
  [tree {:keys [tag label labels scope prefix]}]
  (let [match? (tag-matcher tag)]
    (letfn [(step [node counter]
              (if (q/block? node)
                (let [c        (if (and scope (= scope (first node))) (atom 0) counter)
                      had-map? (map? (second node))
                      num?     (match? node)
                      kind     (when num? (or (get labels (q/tag node)) label))
                      attrs    (cond-> (q/attr node)
                                 num? (assoc :num (let [n (swap! c inc)]
                                                    (if prefix (str prefix n) n)))
                                 kind (assoc :kind kind))
                      kids     (mapv #(step % c) (q/children node))]
                  (if (or had-map? num?)
                    (into [(first node) attrs] kids)
                    (into [(first node)] kids)))
                node))]
      (step tree (atom 0)))))

(defn number-hierarchical
  "Stamp a dotted hierarchical `:num` onto every block matching `:tag`,
  numbering siblings at each nesting depth: \"1\", \"1.1\", \"1.2\", \"2\", …
  With `:prefix` every number is rooted under an outer number — a book stamps
  chapter 3's sections \"3.1\", \"3.1.1\". `:label` stamps a `:kind` alongside,
  as in `number`. Returns a new tree."
  [tree {:keys [tag prefix label]}]
  (let [match? (tag-matcher tag)]
    (letfn [(step [node trail counter]
              (if (q/block? node)
                (if (match? node)
                  (let [trail' (conj trail (swap! counter inc))
                        num    (str/join "." (if prefix (cons prefix trail') trail'))
                        attrs  (cond-> (assoc (q/attr node) :num num)
                                 label (assoc :kind label))
                        c      (atom 0)]
                    (into [(first node) attrs]
                          (mapv #(step % trail' c) (q/children node))))
                  (let [had-map? (map? (second node))
                        kids     (mapv #(step % trail counter) (q/children node))]
                    (if had-map?
                      (into [(first node) (q/attr node)] kids)
                      (into [(first node)] kids))))
                node))]
      (step tree [] (atom 0)))))

;; ---------------------------------------------------------------------------
;; render modes — numbering policy per block family, as data (@render/modes)
;; ---------------------------------------------------------------------------

;; A *render mode* says how one block family is numbered:
;;
;;   :hierarchical  dotted sibling numbering ("2.1", "2.1.3")
;;                  — the default for :sec
;;   :counter       one flat counter per tag ("Theorem 2.1")
;;                  — the default for :def and for ANY custom block
;;   :footnote      a flat, never-prefixed counter, and the blocks are pulled
;;                  out of the flow into a [:footnotes …] group at the document
;;                  end — the default for :footnote; a @ref to one renders as a
;;                  superscript marker (a backend concern, see @render/footnotes)
;;   :none          unnumbered; a label (e.g. "Proof") may still show
;;
;; Config keys per tag: :label (the kind, shown by backends and read by @refs),
;; :counter (share another tag's counter, LaTeX-style), :numbered false ⇒ :none.
;; :eq is a pseudo-tag selecting display equations that carry an :id — an
;; equation you gave an id to is one you intend to reference, so it is numbered.
(def default-modes
  "tag → render-mode config, the defaults every backend starts from. `:*` is the
  fallback for a custom tag with no entry. Override per document with a
  [:render-modes …] block (see doc-modes) or per call via apply-modes."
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
   :footnote {:mode :footnote}
   :*        {:mode :counter}})

(def structural-tags
  "Tags with built-in structural semantics — never picked up by the `:*`
  fallback mode (they either have their own mode entry or are plain document
  structure, prose, or metadata)."
  #{:doc :sec :p :b :i :s :ul :ol :li :task :quote :cite :link :ref :def :code
    :code-block :figure :table :thead :tbody :tr :th :td :caption :diagram
    :result :eval :book :part :refs :render-modes :footnotes})

(defn doc-modes
  "The render-mode configuration a document itself declares: the children of its
  first [:render-modes …] block, one [tag {config}] entry each, as a tag→config
  map — {} when the block is present but empty (a bare [:render-modes] opts into
  the defaults), nil when the document declares none.

      [:render-modes
       [:thm   {:label \"Theorem\"}]
       [:prop  {:label \"Proposition\" :counter :thm}]
       [:proof {:numbered false}]]"
  [tree]
  (when-let [block (first (q/blocks tree :render-modes))]
    (into {} (for [b (q/children block)
                   :when (q/block? b)]
               [(q/tag b) (q/attr b)]))))

(defn- strip-render-modes
  "Drop every [:render-modes …] block from the tree — its [tag {config}] children
  are configuration, not content, and must not be numbered (or rendered)."
  [node]
  (if (q/block? node)
    (let [had-map? (map? (second node))
          kids     (into []
                         (comp (remove #(and (q/block? %) (= :render-modes (q/tag %))))
                               (map strip-render-modes))
                         (q/children node))]
      (if had-map?
        (into [(first node) (q/attr node)] kids)
        (into [(first node)] kids)))
    node))

(defn- pull-blocks
  "Remove every block matching `match?` from the tree (whole subtrees, in
  document order) and return [tree' pulled] — the footnote relocation
  primitive."
  [tree match?]
  (let [acc (atom [])]
    (letfn [(step [node]
              (if (q/block? node)
                (let [had-map? (map? (second node))
                      kids     (into []
                                     (keep (fn [k]
                                             (if (and (q/block? k) (match? k))
                                               (do (swap! acc conj k) nil)
                                               (step k))))
                                     (q/children node))]
                  (if had-map?
                    (into [(first node) (q/attr node)] kids)
                    (into [(first node)] kids)))
                node))]
      [(step tree) @acc])))

(defn- eq-block?
  "A display equation worth numbering: a math code-block carrying an :id."
  [b]
  (and (= :code-block (q/tag b))
       (= :math (:lang (q/attr b)))
       (some? (:id (q/attr b)))))

(defn- mode-of [cfg] (if (false? (:numbered cfg)) :none (:mode cfg :counter)))

(defn- mode-label [tag cfg] (or (:label cfg) (str/capitalize (name tag))))

(defn- resolve-modes
  "Resolve the configured `modes` against a tree: every custom tag present in
  the tree but absent from the config gets the `:*` fallback."
  [tree modes]
  (let [tags     (into #{} (map q/tag) (q/blocks tree))
        fallback (get modes :* {:mode :counter})]
    (into (dissoc modes :*)
          (for [tag tags
                :when (not (or (structural-tags tag) (contains? modes tag)))]
            [tag fallback]))))

(defn apply-modes
  "Run the numbering passes a tag→mode map implies over `tree` and return the
  stamped tree. `:hierarchical` tags are numbered by nesting, `:counter` tags by
  one flat counter each — tags naming the same `:counter` key share a counter,
  each keeping its own `:label` as `:kind` — and `:none` tags are left alone.
  With `:prefix` every number is rooted under an outer number (a book passes the
  chapter number: \"3.1\", \"3.1.2\") — except `:footnote` tags, whose counter is
  always flat and unprefixed, and whose blocks are relocated into one
  [:footnotes …] group appended to the tree. Any [:render-modes …] block is
  consumed — read it with doc-modes first — and stripped from the returned tree."
  ([tree modes] (apply-modes tree modes {}))
  ([tree modes {:keys [prefix]}]
   (let [tree    (strip-render-modes tree)
         modes   (resolve-modes tree modes)
         by      (fn [m] (filter #(= m (mode-of (val %))) modes))
         tree    (reduce (fn [tr [tag cfg]]
                           (number-hierarchical tr {:tag tag :prefix prefix
                                                    :label (:label cfg)}))
                         tree (by :hierarchical))
         groups  (vals (group-by (fn [[tag cfg]] (or (:counter cfg) tag)) (by :counter)))
         tree    (reduce (fn [tr group]
                           (let [tags   (into #{} (map first) group)
                                 match  (if (tags :eq)      ; :eq is a pseudo-tag
                                          (let [real (disj tags :eq)]
                                            (fn [b] (or (real (q/tag b)) (eq-block? b))))
                                          tags)
                                 labels (into {} (for [[tag cfg] group]
                                                   [(if (= :eq tag) :code-block tag)
                                                    (mode-label tag cfg)]))]
                             (number tr {:tag match :labels labels
                                         :prefix (when prefix (str prefix "."))})))
                         tree groups)
         fnotes  (into #{} (map key) (by :footnote))]
     (if (empty? fnotes)
       tree
       (let [numbered      (number tree {:tag fnotes})     ; flat, never prefixed
             [tree' notes] (pull-blocks numbered #(fnotes (q/tag %)))]
         (if (seq notes) (conj tree' (into [:footnotes] notes)) tree'))))))

(defn footnote-tags
  "The set of tags a tag→mode map puts in `:footnote` mode — a backend renders a
  @ref to any of them as a superscript marker (see medl.render/emit-ref)."
  [modes]
  (into #{} (for [[tag cfg] modes
                  :when (and (not (#{:* :eq} tag)) (= :footnote (:mode cfg)))]
              tag)))

(defn env-labels
  "tag → kind label from a tag→mode map, for blocks the numbering passes did not
  stamp (`:none` modes like :proof, or an unnumbered document) — a backend reads
  it when it renders an environment head (see medl.render/render-env)."
  [modes]
  (into {} (for [[tag cfg] modes
                 :when (and (not (#{:* :eq} tag)) (:label cfg))]
             [tag (:label cfg)])))
