;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.analyze
  "Static analysis of a medl document for the language server.

  Positions come from a fence- and code-span-aware scan of the source text;
  the canonical compiled tree (medl.parser) supplies block kinds and labels
  for hover. Everything an LSP request needs — definition, references, hover,
  symbols, completion, diagnostics, rename — is derived here as plain data."
  (:require [clojure.string :as str]
            [clojure.edn :as edn]
            [clojure.walk :as walk]
            [medl.parser :as p]))

;; ---------------------------------------------------------------------------
;; targets
;; ---------------------------------------------------------------------------

(defn basename [uri]
  (-> (str uri) (str/replace #"\\" "/") (str/split #"/") last (str/replace #"\.[^.]*$" "")))

(defn path-segs
  "Path segments of a doc uri — scheme and drive stripped, extension dropped —
  used to match a dotted-namespace qualifier like `:dir.file/id`. The last
  segment is the basename."
  [uri]
  (->> (-> (str uri) (str/replace #"\\" "/") (str/split #"/"))
       (remove str/blank?)
       (remove #(re-matches #"[A-Za-z][A-Za-z0-9+.-]*:" %))   ; file:
       (remove #(re-matches #"[A-Za-z]:" %))                   ; drive C:
       (mapv #(str/replace % #"\.[^.]*$" ""))))

(defn- seg->kw
  "A reference target keyword from a bare name (no leading `:`). Only the basename
  of a `path/to/file/id` shorthand is significant."
  [s]
  (let [s (cond-> s (str/starts-with? s ":") (subs 1))]
    (if (str/includes? s "/")
      (let [segs (str/split s #"/")]
        (keyword (last (butlast segs)) (last segs)))
      (keyword s))))

(defn parse-targets
  "Parse a reference payload (`@` sigils already stripped) into
  {:targets [kw...] :display d}. Three bare-form display selectors mirror the
  reader (@disc009/iss-refdisplay): `name:attr` → an attribute keyword; `name|word`
  → a `:command/word`; `name|\"alias\"` → a string alias. A bracket group's
  space-separated targets carry a plain string `|alias`."
  [content]
  (if-let [[_ nm attr] (re-matches #"([A-Za-z][A-Za-z0-9/_.-]*):([A-Za-z][A-Za-z0-9*+!?_-]*)" content)]
    {:targets [(seg->kw nm)] :display (keyword attr)}
    (let [[tpart dpart] (str/split content #"\|" 2)
          targets (->> (str/split (str/trim tpart) #"\s+") (remove str/blank?) (mapv seg->kw))
          display (when dpart
                    (let [t (str/trim dpart)]
                      (cond
                        (str/starts-with? t "\"") (str/replace t #"^\"|\"$" "")  ; quoted string alias
                        (= 1 (count targets))     (keyword "command" t)          ; bare word → command
                        :else                     t)))]                          ; group alias → string
      {:targets targets :display display})))

;; ---------------------------------------------------------------------------
;; source scan
;; ---------------------------------------------------------------------------

(defn- mask-inline-code
  "Blank out `…`/``…`` code spans (same length) so id/ref scans ignore them."
  [l]
  (let [sb (StringBuilder. ^String l), n (count l)]
    (loop [i 0]
      (if (>= i n)
        (.toString sb)
        (if (= (.charAt l i) \`)
          (let [m     (count (take-while #(= % \`) (subs l i)))
                fence (apply str (repeat m \`))
                end   (.indexOf l fence (+ i m))]
            (if (neg? end)
              (.toString sb)
              (do (doseq [k (range i (+ end m))] (.setCharAt sb k \space))
                  (recur (+ end m)))))
          (recur (inc i)))))))

(defn- find-all [re l]
  (let [m (re-matcher re l)]
    (loop [acc []]
      (if (.find m)
        (recur (conj acc {:start (.start m) :end (.end m)
                          :g1 (.group m 1) :g1-start (.start m 1)}))
        acc))))

;; A bracketed reference group `[@a @b …]`, and a bare `@name` / `@name|display`
;; (a lookbehind keeps `@` from matching mid-word, e.g. an email). Groups are
;; matched first and blanked out so their inner `@`-targets aren't double-counted
;; by the bare scan.
(def ^:private group-ref-re #"\[\s*(@[^\]\n]*)\]")
;; An `@name` glued to a preceding name char — `per-@a`, `pre@a` — is prose, not
;; a ref (@disc010/iss-ref-midword); `[@a]` is the spelling that works mid-word.
(def ^:private midword-ref-re #"(?<=[A-Za-z0-9-])@([A-Za-z][A-Za-z0-9_-]*)")

(def ^:private bare-ref-re  #"(?<![A-Za-z0-9/._-])@([A-Za-z][A-Za-z0-9/_-]*(?:\.[A-Za-z0-9/_-]+)*(?::[A-Za-z][A-Za-z0-9*+!?_-]*|\|\"[^\"\n]*\"|\|[^\s\]]+)?)")
;; An id definition: explicit `:id :x`, or the `{#x}` shorthand.
(def ^:private id-re        #":id\s+(:[A-Za-z][\w.*+!?/-]*)")
(def ^:private sugar-id-re  #"\{#([A-Za-z][\w.*+!?-]*)")
(def ^:private heading-re   #"^(#+)\s+(.+?)\s*$")

(defn- blank-out
  "Copy of `s` with characters in [start,end) replaced by spaces (indices kept)."
  [^String s start end]
  (let [sb (StringBuilder. s)]
    (doseq [k (range start (min end (count s)))] (.setCharAt sb k \space))
    (.toString sb)))

(defn- line-refs
  "References on a (code-masked) line `ml`: bracketed groups plus bare `@name`s,
  each {:targets :display :range}. `rng` builds a range from two columns."
  [ml rng]
  (let [groups (find-all group-ref-re ml)
        masked (reduce (fn [s g] (blank-out s (:start g) (:end g))) ml groups)
        bares  (find-all bare-ref-re masked)]
    (concat
      (map (fn [g] (merge (parse-targets (str/replace (:g1 g) "@" ""))
                          {:range (rng (:start g) (:end g))}))
           groups)
      (map (fn [b] (merge (parse-targets (:g1 b))
                          {:range (rng (:start b) (:end b))}))
           bares))))

(defn- line-defs
  "Id definitions on a (code-masked) line `ml`: explicit `:id :x` and the `{#x}`
  shorthand, each {:id :sugar? :range}. `:sugar?` records which spelling was
  used so rename re-emits it faithfully."
  [ml rng]
  (concat
    (map (fn [mt] {:id (edn/read-string (:g1 mt)) :sugar? false
                   :range (rng (:g1-start mt) (+ (:g1-start mt) (count (:g1 mt))))})
         (find-all id-re ml))
    (map (fn [mt] {:id (keyword (:g1 mt)) :sugar? true
                   :range (rng (:g1-start mt) (+ (:g1-start mt) (count (:g1 mt))))})
         (find-all sugar-id-re ml))))

(defn- scan-to
  "Index after the first line at/after `from` whose trimmed text starts with
  `marker` (EOF if none); used to skip fenced-code and `$$` blocks."
  [lines n from marker]
  (loop [k from]
    (cond
      (>= k n)                                            k
      (str/starts-with? (str/triml (nth lines k)) marker) (inc k)
      :else                                               (recur (inc k)))))

(defn- edn-island-end
  "When line `i` opens a balanced EDN form, index after its last line; else nil.
  Trials `edn/read-string` line by line, like the parser's reader."
  [lines n i]
  (loop [acc "", j i]
    (when (< j n)
      (let [acc' (str acc (nth lines j) "\n")]
        (if (try (edn/read-string acc') true (catch Exception _ false))
          (inc j)
          (recur acc' (inc j)))))))

;; A `[:code-block …]` / `[:code …]` EDN-literal block: its string body is code,
;; not live medl, so ids/refs inside it must be ignored (disc002 issue 1).
(def ^:private code-island-re #"^\[:code(-block)?(\s|\]|$)")

;; A whole-line `{…}` that looks like an intended attribute map (a `:keyword`
;; key or the `{#id}` shorthand), so a malformed one can be flagged rather than
;; silently demoted to prose — the trap that bit a `:title "x" @ref` (two values
;; for one key). A brace form with no keyword (e.g. a prose `{a, b}`) is ignored.
(def ^:private attr-map-attempt-re #"^\{\s*(?:#[A-Za-z]|:)")

(defn- bad-attr-map
  "When line `l` is a single-line `{…}` attribute-map attempt that does NOT read
  as a map, return its {:range :message}; else nil."
  [l i]
  (let [tl (str/triml l)]
    (when (and (str/ends-with? tl "}") (re-find attr-map-attempt-re tl)
               (not (try (map? (edn/read-string (p/desugar tl))) (catch Exception _ false))))
      (let [start (- (count l) (count tl))]
        {:range {:start {:line i :character start}
                 :end   {:line i :character (count l)}}
         :severity 2 :source "medl"
         :message "malformed attribute map — not read as EDN (a map key takes a single value; wrap mixed content like a string + a @ref in a vector)"}))))

(defn- bad-block
  "A `[:…]` line the parser could not read: an error on that block only — the
  parser keeps compiling the rest of the document (@disc010/iss-attr-recovery)."
  [l i message]
  (let [start (- (count l) (count (str/triml l)))]
    {:range {:start {:line i :character start} :end {:line i :character (count l)}}
     :severity 1 :source "medl"
     :message (str "malformed block — not read as EDN: " message)}))

(defn- scan [src]
  (let [lines (vec (str/split-lines src))
        n     (count lines)]
    (loop [i 0, refs [], defs [], headings [], bad []]
      (if (>= i n)
        {:lines lines :refs refs :defs defs :headings headings
         :bad-attrs (vec (remove :midword bad))
         :midword   (vec (keep :midword bad))}
        (let [l  (nth lines i)
              tl (str/triml l)]
          (cond
            ;; fenced code block — skip to the closing ```
            (str/starts-with? tl "```")
            (recur (scan-to lines n (inc i) "```") refs defs headings bad)

            ;; `$$ … $$` display math — skip the block (single- or multi-line)
            (str/starts-with? tl "$$")
            (recur (if (str/index-of (subs tl 2) "$$")
                     (inc i)                              ; closes on the same line
                     (scan-to lines n (inc i) "$$"))
                   refs defs headings bad)

            ;; [:code-block …] / [:code …] EDN island — skip its body so example
            ;; ids/refs in code are not indexed as real definitions/references
            (re-find code-island-re tl)
            (recur (or (edn-island-end lines n i) (inc i)) refs defs headings bad)

            :else
            (let [hm  (re-matches heading-re l)
                  ml  (mask-inline-code l)
                  rng (fn [s e] {:start {:line i :character s} :end {:line i :character e}})]
              (recur (inc i)
                     (into refs (line-refs ml rng))
                     (into defs (line-defs ml rng))
                     (if hm
                       (conj headings {:level (count (nth hm 1)) :title (str/trim (nth hm 2)) :line i})
                       headings)
                     (cond-> (into bad (for [mt (find-all midword-ref-re ml)]
                                         {:midword {:target (keyword (:g1 mt))
                                                    :range  (rng (:start mt) (:end mt))}}))
                       (bad-attr-map l i) (conj (bad-attr-map l i))
                       (p/block-error-at lines i) (conj (bad-block l i (p/block-error-at lines i))))))))))))

(defn- tree-defs
  "Map id -> {:tag .. :label ..} drawn from the compiled tree."
  [tree]
  (let [acc (atom {})]
    (walk/postwalk
      (fn [x]
        (when (and (vector? x) (keyword? (first x)) (map? (second x)) (:id (second x)))
          (let [attrs (second x), tag (first x)
                label (cond
                        (:title attrs) (:title attrs)
                        (= tag :table) (some #(when (and (vector? %) (= :caption (first %)))
                                                (apply str (filter string? (rest %))))
                                             (drop 2 x))
                        (= tag :figure) (not-empty (apply str (filter string? (drop 2 x))))
                        :else nil)]
            (swap! acc assoc (:id attrs) {:tag tag :label label})))
        x)
      tree)
    @acc))

(defn index
  "Compile a full analysis index for one document."
  [uri src]
  (let [{:keys [lines refs defs headings bad-attrs midword]} (scan src)
        tree  (try (p/parse src) (catch Exception _ nil))
        tinfo (if tree (tree-defs tree) {})
        title (when (and (vector? tree) (map? (second tree))) (:title (second tree)))]
    {:uri uri :basename (basename uri) :segs (path-segs uri)
     :lines lines :refs refs :headings headings :defs defs :bad-attrs bad-attrs :midword midword
     :def-ranges (reduce (fn [m {:keys [id range]}] (update m id (fnil conj []) range)) {} defs)
     :tree-info tinfo :doc-title title
     :frontmatter-title (:title (p/frontmatter src))}))

;; ---------------------------------------------------------------------------
;; position helpers
;; ---------------------------------------------------------------------------

(defn- in-range? [r pos]
  (and (= (:line (:start r)) (:line pos))
       (<= (:character (:start r)) (:character pos))
       (<= (:character pos) (:character (:end r)))))

(defn- ref-at [idx pos] (first (filter #(in-range? (:range %) pos) (:refs idx))))
(defn- def-at [idx pos] (some (fn [[id rs]] (when (some #(in-range? % pos) rs) id)) (:def-ranges idx)))

(defn- location [uri range] {:uri uri :range range})

(def ^:private doc-top {:start {:line 0 :character 0} :end {:line 0 :character 0}})

;; The workspace is `basename -> [{:uri :index} ...]`; a basename may hold more
;; than one doc (same-named files in different directories), which must resolve,
;; not fail (see disc001 issue 6).

(defn- all-docs [workspace] (mapcat val workspace))

(defn- ns-matches?
  "Does `segs` (a doc's path segments) satisfy the target namespace `ns*`?
  A plain `file` matches by basename; a dotted `dir.file` matches a path suffix."
  [segs ns*]
  (let [want (str/split ns* #"\.")]
    (= want (vec (take-last (count want) segs)))))

(defn- candidate-docs
  "Workspace docs whose path matches the (possibly dotted) namespace `ns*`,
  resolved in order: an exact dotted match narrows; a plain name matches every
  doc sharing that basename."
  [workspace ns*]
  (let [base (last (str/split ns* #"\."))]
    (->> (get workspace base)
         (filter #(ns-matches? (:segs (:index %)) ns*)))))

;; Shortest-path resolution (@disc009/iss-shortestpath). A bare `@id` resolves in
;; precedence order: current-doc def > nearest-folder def in another doc >
;; a doc named `id`. Folder distance is the tree distance between the two docs'
;; directories, so a same-directory def beats an ancestor one; a tie at the
;; nearest distance is :ambiguous, forcing an explicit `@doc/id` qualification.

(defn- doc-dir [segs] (vec (butlast segs)))

(defn- dir-distance [a b]
  (let [common (count (take-while (fn [[x y]] (= x y)) (map vector a b)))]
    (+ (- (count a) common) (- (count b) common))))

(defn- cross-doc-defs
  "Other workspace docs that define `id`, tagged with their folder distance from
  `idx`, nearest first."
  [idx workspace id]
  (let [home (doc-dir (:segs idx))]
    (->> (all-docs workspace)
         (filter (fn [{:keys [index]}]
                   (and (not= (:uri index) (:uri idx))
                        (seq (get (:def-ranges index) id)))))
         (map (fn [d] (assoc d :dist (dir-distance home (doc-dir (:segs (:index d)))))))
         (sort-by :dist))))

(defn- resolve-target
  "Resolve a target keyword against this index + workspace.
  Returns {:status :ok|:ambiguous|:error|:missing-doc :locations [..] :candidates n
  :target resolved-kw}."
  [idx workspace target]
  (if-let [ns* (namespace target)]
    (let [cands (candidate-docs workspace ns*)
          id    (keyword (name target))]
      (if (empty? cands)
        {:status :missing-doc}
        (let [locs (vec (mapcat (fn [{:keys [uri index]}]
                                  (map #(location uri %) (get (:def-ranges index) id)))
                                cands))]
          (cond
            (empty? locs)       {:status :error}
            (> (count cands) 1) {:status :ambiguous :candidates (count cands) :locations locs}
            :else               {:status :ok :locations locs :target target}))))
    (let [rs (get (:def-ranges idx) target)]
      (if (seq rs)
        {:status :ok :locations (mapv #(location (:uri idx) %) rs) :target target}
        ;; not in this doc: try the nearest def in another doc before a same-named doc
        (let [xdefs   (cross-doc-defs idx workspace target)
              min-d   (:dist (first xdefs))
              nearest (filter #(= min-d (:dist %)) xdefs)]
          (cond
            (= 1 (count nearest))
            (let [{:keys [uri index]} (first nearest)]
              {:status :ok
               :target (keyword (:basename index) (name target))
               :locations (mapv #(location uri %) (get (:def-ranges index) target))})

            (> (count nearest) 1)
            {:status :ambiguous :candidates (count nearest)
             :locations (mapcat (fn [{:keys [uri index]}]
                                  (map #(location uri %) (get (:def-ranges index) target)))
                                nearest)}

            :else   ; no cross-doc def: fall back to a doc named `id`
            (let [cands (candidate-docs workspace (name target))]
              (cond
                (empty? cands)      {:status :error}
                (> (count cands) 1) {:status :ambiguous :candidates (count cands)
                                     :locations (mapv #(location (:uri (:index %)) doc-top) cands)}
                :else               {:status :ok :target target
                                     :locations (mapv #(location (:uri (:index %)) doc-top) cands)}))))))))

;; ---------------------------------------------------------------------------
;; LSP requests
;; ---------------------------------------------------------------------------

(defn definition [idx workspace pos]
  (when-let [r (ref-at idx pos)]
    (vec (mapcat #(:locations (resolve-target idx workspace %)) (:targets r)))))

(defn- cursor-symbol
  "{:basename .. :id ..} that the cursor identifies, via a def or a ref."
  [idx pos]
  (or (when-let [id (def-at idx pos)] {:basename (:basename idx) :id id})
      (when-let [r (ref-at idx pos)]
        (let [t (first (:targets r))]
          {:basename (or (namespace t) (:basename idx)) :id (keyword (name t))}))))

(defn references [idx workspace pos]
  (when-let [{:keys [basename id]} (cursor-symbol idx pos)]
    (->> (all-docs workspace)
         (mapcat (fn [{:keys [uri index]}]
                   (for [r (:refs index)
                         t (:targets r)
                         :when (and (= (keyword (name t)) id)
                                    (= (or (namespace t) (:basename index)) basename))]
                     (location uri (:range r)))))
         vec)))

(defn- describe [idx workspace target]
  (if-let [ns* (namespace target)]
    (let [cands (candidate-docs workspace ns*)
          amb   (when (> (count cands) 1) (str " _(" (count cands) " candidates)_"))]
      (if (empty? cands)
        (str "`" target "` — _document " ns* " not in workspace_")
        (if-let [info (some #(get (:tree-info (:index %)) (keyword (name target))) cands)]
          (str "**" (or (:label info) (name target)) "** — `" (:tag info) "` `" target "`" amb)
          (str "`" target "` — _unresolved in " ns* "_" amb))))
    (if-let [info (get (:tree-info idx) target)]
      (str "**" (or (:label info) (name target)) "** — `" (:tag info) "` `" target "`")
      (if-let [doc (first (candidate-docs workspace (name target)))]
        (str "**" (or (:doc-title (:index doc)) (name target)) "** — document `" target "`")
        (str "`" target "` — _unresolved_")))))

(defn hover [idx workspace pos]
  (when-let [r (ref-at idx pos)]
    {:contents {:kind "markdown"
                :value (str/join "\n\n" (map #(describe idx workspace %) (:targets r)))}}))

(defn- forest
  "Nest a flat, document-ordered list of {:level :sym} section items by heading
  level. Each `:sym` may arrive with `:children` already seeded (its leaf
  blocks); nested subsections are merged in and the combined children sorted by
  source line, so the outline mirrors document order."
  [items min-level]
  (loop [items items, acc []]
    (if (or (empty? items) (< (:level (first items)) min-level))
      [acc items]
      (let [{:keys [level sym]} (first items)
            [children rest*] (forest (rest items) (inc level))
            kids (->> (concat (:children sym) children)
                      (sort-by #(get-in % [:range :start :line])))]
        (recur rest* (conj acc (assoc sym :children (vec kids))))))))

;; LSP SymbolKind numbers for the block tags we surface as symbols.
(def ^:private block-symbol-kind
  {:sec 3 :figure 23 :table 23 :code-block 15 :quote 10
   :uc 23 :task 23 :result 12 :eval 12 :ol 18 :ul 18})

(defn document-symbols
  "`textDocument/documentSymbol`: the `:sec` outline plus every other
  `:id`-bearing block as a leaf under the section it falls in. Section ranges
  span the whole section body so editors can fold them; leaf ranges are the
  line that introduced the block."
  [idx]
  (let [lines    (:lines idx)
        nlines   (count lines)
        headings (vec (:headings idx))
        lr       (fn [ln] {:start {:line ln :character 0}
                           :end   {:line ln :character (max 1 (count (nth lines ln "")))}})
        sec-range (fn [i]
                    (let [{:keys [level line]} (nth headings i)
                          nxt (some (fn [j] (when (<= (:level (nth headings j)) level)
                                              (:line (nth headings j))))
                                    (range (inc i) (count headings)))
                          endln (dec (or nxt nlines))]
                      {:start {:line line :character 0}
                       :end   {:line endln :character (max 1 (count (nth lines endln "")))}}))
        ;; index of the deepest section containing a line = last heading at/before it
        enclosing (fn [ln] (last (keep-indexed (fn [i h] (when (<= (:line h) ln) i)) headings)))
        leaves   (for [[id ranges] (:def-ranges idx)
                       :let [ln   (->> ranges (map #(get-in % [:start :line])) (apply min))
                             info (get (:tree-info idx) id)
                             tag  (:tag info)]
                       :when (not= tag :sec)]      ; section ids are the headings themselves
                   {:line ln
                    :name (str (or (:label info) (name id)))
                    :kind (get block-symbol-kind tag 13)
                    :detail (str (when tag (str (name tag) " ")) ":" (name id))
                    :range (lr ln) :selectionRange (lr ln)})
        sec-items (map-indexed
                    (fn [i h]
                      {:level (:level h)
                       :sym {:name (:title h) :kind 3
                             :range (sec-range i) :selectionRange (lr (:line h))
                             :children (->> leaves
                                            (filter #(= i (enclosing (:line %))))
                                            (mapv #(dissoc % :line)))}})
                    headings)
        orphans  (->> leaves (filter #(nil? (enclosing (:line %)))) (mapv #(dissoc % :line)))]
    (vec (concat orphans (first (forest sec-items 1))))))

(defn folding-ranges
  "`textDocument/foldingRange`: one foldable range per section, spanning the
  heading line to the last line of its body (the line before the next heading of
  the same-or-shallower level, EOF for the last). VS Code does not derive folding
  from `documentSymbol` ranges, so the server must publish these explicitly;
  tree-sitter `queries/folds.scm` covers the non-VS Code editors."
  [idx]
  (let [headings (vec (:headings idx))
        nlines   (count (:lines idx))]
    (vec (keep-indexed
           (fn [i {:keys [level line]}]
             (let [nxt   (some (fn [j] (when (<= (:level (nth headings j)) level)
                                         (:line (nth headings j))))
                               (range (inc i) (count headings)))
                   endln (dec (or nxt nlines))]
               (when (> endln line)
                 {:startLine line :endLine endln :kind "region"})))
           headings))))

(def ^:private tags
  ["b" "i" "s" "code" "link" "ref" "eval" "result" "p" "ul" "ol" "li" "task"
   "table" "thead" "tbody" "tr" "th" "td" "caption" "quote" "cite"
   "figure" "code-block" "sec"])

(defn- shortest-ref
  "The shortest spelling of a ref to `id` defined in workspace doc `d` that
  resolves, from `idx`, to that very def (@disc010/iss-completion-path): bare
  `id` when the shortest-path precedence lands there, else `doc/id`, else a
  dotted path suffix `dir.doc/id`, longer until unique."
  [idx workspace d id]
  (let [segs  (:segs (:index d))
        uri   (:uri (:index d))
        hits? (fn [kw] (let [r (resolve-target idx workspace kw)]
                         (and (= :ok (:status r)) (some #(= uri (:uri %)) (:locations r)))))
        cands (cons (keyword (name id))
                    (for [k (range 1 (inc (count segs)))]
                      (keyword (str/join "." (take-last k segs)) (name id))))]
    (or (first (filter hits? cands)) (second cands))))

(defn- ref-text [kw] (if (namespace kw) (str (namespace kw) "/" (name kw)) (name kw)))

(defn completion
  "Completion items at `pos`. `opts` `{:ref-style \"shortest\"|\"qualified\"}`:
  an `@` candidate from another doc inserts the shortest spelling that resolves
  to it (default), or always `doc/id`."
  ([idx workspace pos] (completion idx workspace pos {}))
  ([idx workspace pos opts]
  (let [line   (nth (:lines idx) (:line pos) "")
        before (subs line 0 (min (count line) (:character pos)))]
    (cond
      ;; after `@name:` → an attribute / form selector (@disc009/iss-refdisplay)
      (re-find #"@[A-Za-z0-9/_.-]+:[A-Za-z0-9*+!?_-]*$" before)
      (mapv (fn [k] {:label (name k) :kind 5 :detail "display attribute"})
            [:title :short :full :plural :plural-short :plural-full])

      ;; after `@name|` → a renderer command (or a quoted "alias")
      (re-find #"@[A-Za-z0-9/_.-]+\|[A-Za-z0-9*+!?_-]*$" before)
      [{:label "pl" :kind 3 :detail "command: plural"}]

      ;; a ref name context: an `@` (optionally opened by `[`) with only ref-name
      ;; chars typed since it — bare `@id` or the start of a `[@id` group.
      (re-find #"@[A-Za-z0-9/_.-]*$" before)
      (vec (concat
             (map (fn [id] {:label (name id) :kind 18 :detail "id (this document)"})
                  (keys (:def-ranges idx)))
             (distinct
               (for [{:keys [index] :as d} (all-docs workspace)
                     :when (not= (:uri index) (:uri idx))
                     id (keys (:def-ranges index))
                     :let [text (if (= "qualified" (:ref-style opts))
                                  (str (:basename index) "/" (name id))
                                  (ref-text (shortest-ref idx workspace d id)))]]
                 {:label text :insertText text :kind 18
                  :detail (str/join "/" (take-last 3 (:segs index)))}))))

      :else
      (mapv (fn [t] {:label t :kind 14 :detail "block tag"}) tags)))))

;; Reader tags a `{#name}` id could be confused with. A tagged literal as the
;; first key of a map is a non-pattern (tags live in value position), so the
;; `{#name}` shorthand always wins — but warn so the clash is never silent.
(def ^:private reader-tags #{"inst" "uuid" "md"})

(defn- ambiguous-spellings
  "For an ambiguous `target`, the qualified spelling of each candidate that would
  resolve to it alone (@disc010/iss-ambiguity): `doc/id` (dotted when basenames
  collide) for a tied def, a dotted doc path for a tied doc name."
  [idx workspace target locations]
  (let [uris  (distinct (map :uri locations))
        docs  (keep (fn [u] (first (filter #(= u (:uri (:index %))) (all-docs workspace)))) uris)
        id    (keyword (name target))]
    (vec (for [d docs]
           (if (seq (get (:def-ranges (:index d)) id))
             (ref-text (shortest-ref idx workspace d id))
             (let [segs (:segs (:index d))]
               (or (first (for [k (range 2 (inc (count segs)))
                                :let [ns* (str/join "." (take-last k segs))]
                                :when (= 1 (count (candidate-docs workspace ns*)))]
                            ns*))
                   (str/join "." segs))))))))

(defn diagnostics [idx workspace]
  (let [dups (->> (:def-ranges idx)
                  (filter (fn [[_ rs]] (> (count rs) 1)))
                  (mapcat (fn [[id rs]]
                            (map (fn [r] {:range r :severity 1 :source "medl"
                                          :message (str "duplicate :id " id)}) rs))))
        tag-clash (for [d (:defs idx)
                        :when (and (:sugar? d) (contains? reader-tags (name (:id d))))]
                    {:range (:range d) :severity 2 :source "medl"
                     :message (str "`{#" (name (:id d)) "}` id shorthand shadows the reader tag #"
                                   (name (:id d)) " — use `{:id :" (name (:id d)) "}` if a tagged literal was meant")})
        unresolved (for [r (:refs idx), t (:targets r)
                         :let [{:keys [status locations]} (resolve-target idx workspace t)
                               spell (when (= :ambiguous status)
                                       (ambiguous-spellings idx workspace t locations))]
                         :when (not= :ok status)]
                     (cond-> {:range (:range r) :source "medl"
                              :severity (if (= :error status) 1 2)   ; missing-doc/ambiguous are warnings
                              :message (case status
                                         :missing-doc (str "referenced document not in workspace: " t)
                                         :ambiguous   (str "ambiguous reference @" (ref-text t) ": "
                                                           (str/join ", " (map #(str "@" %) spell)))
                                         (str "unresolved reference: " t))}
                       spell (assoc :data {:target (ref-text t) :candidates spell})))
        ;; `per-@a` — an `@` glued to a word is prose; hint only when the name is
        ;; a real target, so `user@example.com` stays quiet
        midword (for [{:keys [target range]} (:midword idx)
                      :when (= :ok (:status (resolve-target idx workspace target)))]
                  {:range range :severity 4 :source "medl"
                   :message (str "not a reference: an `@` after a word char is prose — write `[@"
                                 (name target) "]`")
                   :data {:replace (str "[@" (name target) "]")}})
        ;; @disc009/iss-firstheader. A leading `#` is now sugar for the document
        ;; title (promoted when the frontmatter sets none). Two lints:
        ;;   (b) a lone leading `#` *and* a frontmatter `:title` — redundant when
        ;;       equal, a conflict when they differ. The single-h1 guard keeps a
        ;;       normal `# Process` first section (a doc with several `#`s) clear.
        ;;   (a) an explicit `{#id}` on a promoted title heading is ignored, since
        ;;       :doc takes its identity from the filename (@refs rule 3).
        hs        (:headings idx)
        h1s       (filter #(= 1 (:level %)) hs)
        first-h   (first (sort-by :line hs))
        fm-title  (:frontmatter-title idx)
        hrange    (fn [h] {:start {:line (:line h) :character 0}
                           :end   {:line (:line h) :character 0}})
        firsthead (when (and first-h (= 1 (:level first-h)))
                    (cond
                      (and fm-title (= 1 (count h1s)))
                      [{:range (hrange first-h)
                        :severity (if (= fm-title (:title first-h)) 2 1)
                        :source "medl"
                        :message (if (= fm-title (:title first-h))
                                   (str "redundant leading `#` heading — the document title is already set to \""
                                        fm-title "\" in the frontmatter")
                                   (str "title conflict — the frontmatter sets :title \"" fm-title
                                        "\" but the leading `#` heading says \"" (:title first-h) "\""))}]

                      (nil? fm-title)   ; promotion happened: flag an ignored id on the title heading
                      (for [d (:defs idx)
                            :when (= (get-in d [:range :start :line]) (inc (:line first-h)))]
                        {:range (:range d) :severity 2 :source "medl"
                         :message (str "`{#" (name (:id d)) "}` on the document-title heading is ignored — "
                                       ":doc takes its identity from the filename, not an :id")})))]
    (vec (concat dups tag-clash (:bad-attrs idx) unresolved midword firsthead))))

(defn code-actions
  "Quick fixes for the diagnostics in a `textDocument/codeAction` request
  (@disc010/iss-ambiguity, @disc010/iss-ref-midword): qualify an ambiguous ref
  as each candidate, or bracket a mid-word `@name`."
  [idx uri diags]
  (vec
    (for [d diags
          :let [{:keys [target candidates replace]} (:data d)
                {:keys [start end]} (:range d)
                line  (nth (:lines idx) (:line start) "")
                text  (subs line (min (count line) (:character start)) (min (count line) (:character end)))]
          fix   (cond
                  replace    [[(str "Write " replace) replace]]
                  candidates (for [c candidates]
                               [(str "Qualify as @" c)
                                (str/replace-first text (str "@" target) (str "@" c))]))]
      {:title (first fix) :kind "quickfix" :diagnostics [d]
       :edit {:changes {uri [{:range (:range d) :newText (second fix)}]}}})))

(defn- target->name [t] (if (namespace t) (str (namespace t) "/" (name t)) (name t)))

(defn- rebuild-ref
  "Re-emit a reference in source form after a rename: a single target is the bare
  `@name` (with a preserved `|display`), several targets the `[@a @b …]` group."
  [r id new-name base-of target-base]
  (let [names (->> (:targets r)
                   (map (fn [t]
                          (let [tb (or (namespace t) base-of)]
                            (if (and (= (keyword (name t)) id) (= tb target-base))
                              (if (namespace t) (str (namespace t) "/" new-name) new-name)
                              (target->name t))))))
        disp  (when-let [d (:display r)]
                (cond
                  (and (keyword? d) (= "command" (namespace d))) (str "|" (name d))   ; command → |word
                  (keyword? d)                                   (str ":" (name d))   ; attribute → :attr
                  :else                                          (str "|\"" d "\"")))] ; string alias → |"…"
    (if (= 1 (count names))
      (str "@" (first names) disp)
      (str "[" (str/join " " (map #(str "@" %) names)) "]"))))

(defn rename
  "WorkspaceEdit changes-map {uri [{:range :newText}]} renaming the symbol at pos."
  [idx workspace pos new-name]
  (when-let [{:keys [basename id]} (cursor-symbol idx pos)]
    (->> (all-docs workspace)
         (keep (fn [{:keys [uri index]}]
                 (let [def-edits (when (= (:basename index) basename)
                                   (for [d (:defs index) :when (= (:id d) id)]
                                     {:range (:range d)
                                      :newText (if (:sugar? d) new-name (str ":" new-name))}))
                       ref-edits (for [r (:refs index)
                                       :when (some (fn [t]
                                                     (and (= (keyword (name t)) id)
                                                          (= (or (namespace t) (:basename index)) basename)))
                                                   (:targets r))]
                                   {:range (:range r)
                                    :newText (rebuild-ref r id new-name (:basename index) basename)})
                       edits (vec (concat def-edits ref-edits))]
                   (when (seq edits) [uri edits]))))
         (into {}))))