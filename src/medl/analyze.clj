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
  "A `[[ ]]` target keyword: `:`-prefixed canonically (a leading `:` is stripped
  if present, a bare target accepted leniently). Only the basename of a
  `path/to/file/id` shorthand is significant."
  [s]
  (let [s (cond-> s (str/starts-with? s ":") (subs 1))]
    (if (str/includes? s "/")
      (let [segs (str/split s #"/")]
        (keyword (last (butlast segs)) (last segs)))
      (keyword s))))

(defn parse-targets
  "Parse the inside of a [[...]] shorthand into {:targets [kw...] :display d}."
  [content]
  (let [[tpart dpart] (str/split content #"\|" 2)
        targets (->> (str/split (str/trim tpart) #"\s+") (remove str/blank?) (mapv seg->kw))
        display (when dpart
                  (let [t (str/trim dpart)]
                    (if (str/starts-with? t ":") (keyword (subs t 1)) dpart)))]
    {:targets targets :display display}))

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

(def ^:private ref-re     #"\[\[([^\]]+)\]\]")
(def ^:private id-re      #":id\s+(:[A-Za-z][\w.*+!?/-]*)")
(def ^:private heading-re #"^(#+)\s+(.+?)\s*$")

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

(defn- scan [src]
  (let [lines (vec (str/split-lines src))
        n     (count lines)]
    (loop [i 0, refs [], defs [], headings []]
      (if (>= i n)
        {:lines lines :refs refs :defs defs :headings headings}
        (let [l  (nth lines i)
              tl (str/triml l)]
          (cond
            ;; fenced code block — skip to the closing ```
            (str/starts-with? tl "```")
            (recur (scan-to lines n (inc i) "```") refs defs headings)

            ;; `$$ … $$` display math — skip the block (single- or multi-line)
            (str/starts-with? tl "$$")
            (recur (if (str/index-of (subs tl 2) "$$")
                     (inc i)                              ; closes on the same line
                     (scan-to lines n (inc i) "$$"))
                   refs defs headings)

            ;; [:code-block …] / [:code …] EDN island — skip its body so example
            ;; ids/refs in code are not indexed as real definitions/references
            (re-find code-island-re tl)
            (recur (or (edn-island-end lines n i) (inc i)) refs defs headings)

            :else
            (let [hm  (re-matches heading-re l)
                  ml  (mask-inline-code l)
                  rng (fn [s e] {:start {:line i :character s} :end {:line i :character e}})]
              (recur (inc i)
                     (into refs (map (fn [mt]
                                       (merge (parse-targets (:g1 mt))
                                              {:range (rng (:start mt) (:end mt))}))
                                     (find-all ref-re ml)))
                     (into defs (map (fn [mt]
                                       {:id (edn/read-string (:g1 mt))
                                        :range (rng (:g1-start mt) (+ (:g1-start mt) (count (:g1 mt))))})
                                     (find-all id-re ml)))
                     (if hm
                       (conj headings {:level (count (nth hm 1)) :title (str/trim (nth hm 2)) :line i})
                       headings)))))))))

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
  (let [{:keys [lines refs defs headings]} (scan src)
        tree  (try (p/parse src) (catch Exception _ nil))
        tinfo (if tree (tree-defs tree) {})
        title (when (and (vector? tree) (map? (second tree))) (:title (second tree)))]
    {:uri uri :basename (basename uri) :segs (path-segs uri)
     :lines lines :refs refs :headings headings
     :def-ranges (reduce (fn [m {:keys [id range]}] (update m id (fnil conj []) range)) {} defs)
     :tree-info tinfo :doc-title title}))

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

(defn- resolve-target
  "Resolve a target keyword against this index + workspace.
  Returns {:status :ok|:ambiguous|:error|:missing-doc :locations [..] :candidates n}."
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
            :else               {:status :ok :locations locs}))))
    (let [rs (get (:def-ranges idx) target)]
      (if (seq rs)
        {:status :ok :locations (mapv #(location (:uri idx) %) rs)}
        (let [cands (candidate-docs workspace (name target))]   ; bare doc keyword
          (cond
            (empty? cands)      {:status :error}
            (> (count cands) 1) {:status :ambiguous :candidates (count cands)
                                 :locations (mapv #(location (:uri (:index %)) doc-top) cands)}
            :else               {:status :ok
                                 :locations (mapv #(location (:uri (:index %)) doc-top) cands)}))))))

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

(defn completion [idx workspace pos]
  (let [line   (nth (:lines idx) (:line pos) "")
        before (subs line 0 (min (count line) (:character pos)))
        lb     (str/last-index-of before "[[")]
    (if (and lb (not (str/index-of (subs before lb) "]]")))
      (vec (concat
             (map (fn [id] {:label (str ":" (name id)) :kind 18 :detail "id (this document)"})
                  (keys (:def-ranges idx)))
             (distinct
               (for [{:keys [index]} (all-docs workspace)
                     :when (not= (:basename index) (:basename idx))
                     id (keys (:def-ranges index))]
                 {:label (str ":" (:basename index) "/" (name id)) :kind 18 :detail "id (other document)"}))))
      (mapv (fn [t] {:label t :kind 14 :detail "block tag"}) tags))))

(defn diagnostics [idx workspace]
  (let [dups (->> (:def-ranges idx)
                  (filter (fn [[_ rs]] (> (count rs) 1)))
                  (mapcat (fn [[id rs]]
                            (map (fn [r] {:range r :severity 1 :source "medl"
                                          :message (str "duplicate :id " id)}) rs))))
        unresolved (for [r (:refs idx), t (:targets r)
                         :let [{:keys [status candidates]} (resolve-target idx workspace t)]
                         :when (not= :ok status)]
                     {:range (:range r) :source "medl"
                      :severity (if (= :error status) 1 2)   ; missing-doc/ambiguous are warnings
                      :message (case status
                                 :missing-doc (str "referenced document not in workspace: " t)
                                 :ambiguous   (str "ambiguous reference: " t " (" candidates " candidates)")
                                 (str "unresolved reference: " t))})]
    (vec (concat dups unresolved))))

(defn- target->src [t] (str ":" (if (namespace t) (str (namespace t) "/" (name t)) (name t))))

(defn- rebuild-ref [r id new-name base-of target-base]
  (let [body (->> (:targets r)
                  (map (fn [t]
                         (let [tb (or (namespace t) base-of)]
                           (if (and (= (keyword (name t)) id) (= tb target-base))
                             (str ":" (if (namespace t) (str (namespace t) "/" new-name) new-name))
                             (target->src t)))))
                  (str/join " "))
        disp (when-let [d (:display r)] (str "|" (if (keyword? d) d d)))]
    (str "[[" body disp "]]")))

(defn rename
  "WorkspaceEdit changes-map {uri [{:range :newText}]} renaming the symbol at pos."
  [idx workspace pos new-name]
  (when-let [{:keys [basename id]} (cursor-symbol idx pos)]
    (->> (all-docs workspace)
         (keep (fn [{:keys [uri index]}]
                 (let [def-edits (when (= (:basename index) basename)
                                   (map (fn [r] {:range r :newText (str ":" new-name)})
                                        (get (:def-ranges index) id)))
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
