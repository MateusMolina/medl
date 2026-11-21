;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.analyze
  "Analysis of medl documents (@analysis) and what the language server answers
  from it (@lsp).

  One reading (@lsp/principles): a document's references, ids, heads and
  sections are the blocks @parser reads, found through the source ranges the
  parser leaves on them as metadata; nothing here scans the text on its own.
  Positions and ranges are the LSP's, counted from 0 (@lsp/position)."
  (:require [clojure.string :as str]
            [medl.parser :as p]
            [medl.query :as q]))

;; ---------------------------------------------------------------------------
;; documents
;; ---------------------------------------------------------------------------

(defn basename [uri]
  (-> (str uri) (str/replace #"\\" "/") (str/split #"/") last (str/replace #"\.[^.]*$" "")))

(defn path-segs
  "Path segments of a doc uri — scheme and drive stripped, extension dropped —
  used to match a dotted namespace `dir.doc`. The last segment is the basename."
  [uri]
  (->> (-> (str uri) (str/replace #"\\" "/") (str/split #"/"))
       (remove str/blank?)
       (remove #(re-matches #"[A-Za-z][A-Za-z0-9+.-]*:" %))   ; file:
       (remove #(re-matches #"[A-Za-z]:" %))                   ; drive C:
       (mapv #(str/replace % #"\.[^.]*$" ""))))

(defn- block? [x] (and (vector? x) (keyword? (first x))))

(defn- lsp-range
  "A parser range [[line col] [line col]] as an LSP range."
  [[[l1 c1] [l2 c2]]]
  {:start {:line l1 :character c1} :end {:line l2 :character c2}})

(def ^:private doc-top {:start {:line 0 :character 0} :end {:line 0 :character 0}})

(defn- name->kw
  "A reference name → its target keyword, as @parser reads it: `path/to/doc/id`
  keeps `doc/id`."
  [s]
  (if (str/includes? s "/")
    (let [segs (str/split s #"/")] (keyword (last (butlast segs)) (last segs)))
    (keyword s)))

(defn- blocks-in
  "Every block of `x` in document order, those in attribute values included."
  [x]
  (cond
    (block? x) (cons x (mapcat blocks-in (rest x)))
    (map? x)   (mapcat blocks-in (vals x))
    (coll? x)  (mapcat blocks-in x)
    :else      nil))

(defn- by-start [rs] (sort-by (juxt #(get-in % [:range :start :line]) #(get-in % [:range :start :character])) rs))

;; --- sections and symbols (@lsp/source-range, @lsp/lsp-symbols) -------------

(defn- sec-range
  "A heading's `:sec` runs from its line to the line before the next heading at
  its level or above, or to the end of the document (@lsp/source-range)."
  [{:keys [line level]} headings lines]
  (let [nxt (some (fn [h] (when (and (> (:line h) line) (<= (:level h) level)) (:line h)))
                  (sort-by :line headings))
        end (max line (dec (or nxt (count lines))))]
    {:start {:line line :character 0}
     :end   {:line end :character (count (nth lines end ""))}}))

(defn- block-range [b headings lines]
  (let [m (meta b)]
    (cond (::p/heading m) (sec-range (::p/heading m) headings lines)
          (::p/range m)   (lsp-range (::p/range m))
          (::p/id-range m) (lsp-range (::p/id-range m)))))

(def ^:private symbol-kind
  {:sec 3 :figure 23 :table 23 :code-block 15 :quote 10 :def 13 :req 13})

(defn- symbols-of
  "Document symbols for `b` and the blocks in it: a `:sec` holds the symbols
  of its content; any other block with an `:id` is a symbol beside the
  symbols in it."
  [b headings lines]
  (if-not (block? b)
    []
    (let [tag  (first b)
          id   (q/id b)
          kids (mapcat #(symbols-of % headings lines) (q/children b))]
      (if (or (= :sec tag) id)
        (let [head  (q/head b)
              rng   (or (block-range b headings lines)
                        (some-> (meta head) ::p/range lsp-range)
                        doc-top)
              sel   (or (some-> (meta head) ::p/range lsp-range)
                        (some-> (meta b) ::p/id-range lsp-range)
                        rng)
              sym   {:name (or (q/head-text b) (some-> id name) (name tag))
                     :kind (get symbol-kind tag 13)
                     :detail (str (name tag) (when id (str " :" (name id))))
                     :range rng :selectionRange sel}]
          (if (= :sec tag)
            [(assoc sym :children (vec kids))]
            (cons (assoc sym :children []) kids)))
        kids))))

;; --- the index -----------------------------------------------------------------

(defn index
  "What analysis needs of one document, read by @parser: its references, ids,
  sections, glued names and the parser's diagnostics."
  [uri src]
  (let [{:keys [tree diagnostics glued titles]}
        (try (p/parse* src) (catch Exception _ {:tree [:doc] :diagnostics []}))
        lines    (vec (str/split-lines src))
        blocks   (blocks-in tree)
        headings (concat (keep #(::p/heading (meta %)) blocks)
                         (map (fn [l] {:line l :level 1}) titles))
        refs     (vec (by-start
                       (for [b blocks
                             :when (and (= :ref (first b)) (::p/range (meta b)))
                             :let [m (meta b), ts (filterv keyword? (q/children b))]]
                         {:targets ts
                          :display (:display (q/attr b))
                          :range (lsp-range (::p/range m))
                          :target-ranges (if (= (count ts) (count (::p/targets m)))
                                           (mapv lsp-range (::p/targets m))
                                           (vec (repeat (count ts) (lsp-range (::p/range m)))))})))
        defs     (vec (by-start
                       (for [b blocks
                             :let [id (q/id b)]
                             :when (and id (not= :doc (first b)))
                             :let [r (or (some-> (meta b) ::p/id-range lsp-range) doc-top)]]
                         {:id id :tag (first b) :head (q/head-text b) :range r})))]
    {:uri uri :basename (basename uri) :segs (path-segs uri)
     :lines lines :refs refs :defs defs
     :def-ranges (reduce (fn [m {:keys [id range]}] (update m id (fnil conj []) range)) {} defs)
     :symbols (vec (mapcat #(symbols-of % headings lines) (q/children tree)))
     :secs (vec (for [b blocks :when (= :sec (first b)) :let [r (block-range b headings lines)] :when r] r))
     :glued (vec (for [{:keys [line col name]} glued]
                   {:target (name->kw name)
                    :range {:start {:line line :character col}
                            :end {:line line :character (+ col 1 (count name))}}}))
     :parser-diagnostics diagnostics
     :doc-title (q/head-text tree)}))

;; ---------------------------------------------------------------------------
;; resolution (@analysis/resolution)
;; ---------------------------------------------------------------------------

;; The workspace is `basename -> [{:uri :index} ...]`; a basename may hold more
;; than one document (same-named files in different folders).

(defn- all-docs [workspace] (mapcat val workspace))

(defn- ns-matches?
  "Does `segs` (a doc's path segments) satisfy the target namespace `ns*`?
  A plain `doc` matches by basename; a dotted `dir.doc` matches a path suffix."
  [segs ns*]
  (let [want (str/split ns* #"\.")]
    (= want (vec (take-last (count want) segs)))))

(defn- candidate-docs [workspace ns*]
  (->> (get workspace (last (str/split ns* #"\.")))
       (filter #(ns-matches? (:segs (:index %)) ns*))))

(defn- doc-dir [segs] (vec (butlast segs)))

(defn- dir-distance [a b]
  (let [common (count (take-while (fn [[x y]] (= x y)) (map vector a b)))]
    (+ (- (count a) common) (- (count b) common))))

(defn- cross-doc-defs
  "Other workspace docs that define `id`, with their @analysis/folder-distance
  from `idx`, nearest first."
  [idx workspace id]
  (let [home (doc-dir (:segs idx))]
    (->> (all-docs workspace)
         (filter (fn [{:keys [index]}]
                   (and (not= (:uri index) (:uri idx)) (seq (get (:def-ranges index) id)))))
         (map (fn [d] (assoc d :dist (dir-distance home (doc-dir (:segs (:index d)))))))
         (sort-by :dist))))

(defn- block-at [uri index id]
  {:uri uri :id id :locations (mapv (fn [r] {:uri uri :range r}) (get (:def-ranges index) id))})

(defn- doc-at [uri] {:uri uri :id nil :locations [{:uri uri :range doc-top}]})

(defn- answer
  "A resolution: `:ok` with its `:block`, or `:ambiguous` with its `:blocks`;
  `:locations` are where they are written."
  [status target blocks]
  (case status
    :ok        {:status :ok :target target :block (first blocks) :locations (:locations (first blocks))}
    :ambiguous {:status :ambiguous :blocks (vec blocks) :candidates (count blocks)
                :locations (vec (mapcat :locations blocks))}
    {:status status}))

(defn resolve-target
  "Resolve a target keyword from the document `idx` against `workspace`:
  {:status :ok|:ambiguous|:error|:missing-doc, :target, :block {:uri :id},
  :blocks, :locations}. `:id` is nil for a document."
  [idx workspace target]
  (if-let [ns* (namespace target)]
    (let [cands (candidate-docs workspace ns*)
          id    (keyword (name target))
          hits  (filter #(seq (get (:def-ranges (:index %)) id)) cands)]
      (cond
        (empty? cands)      (answer :missing-doc target nil)
        (empty? hits)       (answer :error target nil)
        (> (count cands) 1) (answer :ambiguous target (map #(block-at (:uri %) (:index %) id) hits))
        :else               (answer :ok target [(block-at (:uri (first hits)) (:index (first hits)) id)])))
    (if (seq (get (:def-ranges idx) target))
      (answer :ok target [(block-at (:uri idx) idx target)])
      (let [xdefs   (cross-doc-defs idx workspace target)
            nearest (filter #(= (:dist (first xdefs)) (:dist %)) xdefs)]
        (cond
          (= 1 (count nearest))
          (let [{:keys [uri index]} (first nearest)]
            (answer :ok (keyword (:basename index) (name target)) [(block-at uri index target)]))
          (seq nearest)
          (answer :ambiguous target (map #(block-at (:uri %) (:index %) target) nearest))
          :else
          (let [cands (candidate-docs workspace (name target))]
            (cond
              (empty? cands)      (answer :error target nil)
              (> (count cands) 1) (answer :ambiguous target (map #(doc-at (:uri %)) cands))
              :else               (answer :ok target [(doc-at (:uri (first cands)))]))))))))

(defn- same-block? [a b] (and a b (= (:uri a) (:uri b)) (= (:id a) (:id b))))

(defn- index-of [workspace uri] (some #(when (= uri (:uri %)) (:index %)) (all-docs workspace)))

(defn- spelling [kw] (if (namespace kw) (str (namespace kw) "/" (name kw)) (name kw)))

(defn shortest-spelling
  "The @analysis/shortest-spelling of `blk` ({:uri :id}) from the document
  `idx`: its bare `:id`, else `doc/id`, else `dir.doc/id`; nil when none
  resolves to it alone, as for a document."
  [idx workspace {:keys [uri id] :as blk}]
  (when id
    (let [segs (:segs (index-of workspace uri))
          base (last segs)
          dir  (last (butlast segs))]
      (->> [(keyword (name id))
            (keyword base (name id))
            (when dir (keyword (str dir "." base) (name id)))]
           (remove nil?)
           (filter #(let [r (resolve-target idx workspace %)]
                      (and (= :ok (:status r)) (same-block? blk (:block r)))))
           first
           (#(some-> % spelling))))))

;; ---------------------------------------------------------------------------
;; positions (@lsp/lsp-reading)
;; ---------------------------------------------------------------------------

(defn- before? [a b] (or (< (:line a) (:line b)) (and (= (:line a) (:line b)) (<= (:character a) (:character b)))))

(defn- in-range?
  "Does `pos` lie in `r`? A position right after the range's last character
  counts, so a cursor at the end of a name is on it."
  [r pos]
  (and (before? (:start r) pos) (before? pos (:end r))))

(defn- ref-at [idx pos] (first (filter #(in-range? (:range %) pos) (:refs idx))))

(defn- target-at
  "[target range] of the @tree/reference-target whose range holds `pos`."
  [idx pos]
  (some (fn [r] (some (fn [[t tr]] (when (in-range? tr pos) [t tr]))
                      (map vector (:targets r) (:target-ranges r))))
        (:refs idx)))

(defn- def-at [idx pos] (first (filter #(in-range? (:range %) pos) (:defs idx))))

(defn- symbol-at
  "The block a @lsp/symbol names: the `:id` at `pos`, or what the target at
  `pos` resolves to."
  [idx workspace pos]
  (if-let [d (def-at idx pos)]
    {:uri (:uri idx) :id (:id d)}
    (when-let [[t] (target-at idx pos)]
      (let [r (resolve-target idx workspace t)]
        (when (= :ok (:status r)) (:block r))))))

;; ---------------------------------------------------------------------------
;; LSP requests
;; ---------------------------------------------------------------------------

(defn definition
  "@lsp/lsp-definition: where each target of the reference at `pos` resolves,
  every candidate of an ambiguous one."
  [idx workspace pos]
  (when-let [r (ref-at idx pos)]
    (vec (mapcat #(:locations (resolve-target idx workspace %)) (:targets r)))))

(defn- every-target
  "[doc-index target range] for every target of the workspace."
  [workspace]
  (for [{:keys [index]} (all-docs workspace)
        r (:refs index)
        [t tr] (map vector (:targets r) (:target-ranges r))]
    [index t tr]))

(defn references
  "@lsp/lsp-references: every target that resolves to the symbol's block, and
  its `:id` when `include-decl?`."
  [idx workspace pos include-decl?]
  (when-let [blk (symbol-at idx workspace pos)]
    (vec (concat
          (when (and include-decl? (:id blk))
            (:locations (block-at (:uri blk) (index-of workspace (:uri blk)) (:id blk))))
          (for [[index t tr] (every-target workspace)
                :when (same-block? blk (:block (resolve-target index workspace t)))]
            {:uri (:uri index) :range tr})))))

(defn- describe [workspace {:keys [uri id]}]
  (let [index (index-of workspace uri)]
    (if id
      (let [d (first (filter #(= id (:id %)) (:defs index)))]
        (str "**" (or (:head d) (name id)) "** `" (:tag d) "`"))
      (str "**" (or (:doc-title index) (:basename index)) "** `:doc`"))))

(defn hover
  "@lsp/lsp-hover: for each target of the reference at `pos` that resolves, the
  head of its block, else its `:id` or document name, with its tag."
  [idx workspace pos]
  (when-let [r (ref-at idx pos)]
    (let [shown (for [t (:targets r)
                      :let [res (resolve-target idx workspace t)]
                      :when (= :ok (:status res))]
                  (describe workspace (:block res)))]
      (when (seq shown)
        {:contents {:kind "markdown" :value (str/join "\n\n" shown)}}))))

(defn document-symbols [idx] (:symbols idx))

(defn folding-ranges
  "@lsp/lsp-folding: one range for each `:sec` over more than one line."
  [idx]
  (vec (for [{:keys [start end]} (:secs idx)
             :when (> (:line end) (:line start))]
         {:startLine (:line start) :endLine (:line end) :kind "region"})))

(defn- ref-context
  "The column after the `@` before `pos` when @parser would read that `@` as a
  reference, a name typed after it (@lsp/lsp-completion); nil otherwise."
  [idx pos]
  (let [lines  (:lines idx)
        line   (nth lines (:line pos) "")
        ch     (min (count line) (:character pos))
        before (subs line 0 ch)]
    (when-let [typed (second (re-find #"@([A-Za-z0-9/_.-]*)$" before))]
      (let [at    (- ch (count typed) 1)
            line' (str before "x" (subs line ch))
            src   (str/join "\n" (assoc (if (< (:line pos) (count lines)) lines (conj lines "")) (:line pos) line'))
            tree  (:tree (p/parse* src))]
        (when (some #(and (= :ref (first %))
                          (= [(:line pos) at] (first (::p/range (meta %)))))
                    (blocks-in tree))
          (inc at))))))

(defn completion
  "@lsp/lsp-completion: after an `@` read as a reference, every `:id` of the
  workspace with a shortest spelling from this document, inserted as it, or as
  `doc/id` when `{:ref-style \"qualified\"}` (@lsp/lsp-completion-qualified)."
  ([idx workspace pos] (completion idx workspace pos {}))
  ([idx workspace pos opts]
   (when-let [from (ref-context idx pos)]
     (let [rng {:start {:line (:line pos) :character from} :end pos}]
       (vec (distinct
             (for [{:keys [uri index]} (all-docs workspace)
                   {:keys [id tag head]} (:defs index)
                   :let [short (shortest-spelling idx workspace {:uri uri :id id})]
                   :when short
                   :let [text (if (= "qualified" (:ref-style opts)) (str (:basename index) "/" (name id)) short)]]
               {:label text :kind 18 :detail (str (name tag) (when head (str " " head)))
                :textEdit {:range rng :newText text}})))))))

;; --- diagnostics and fixes (@lsp/diagnostics, @lsp/code-actions) ---------------

(defn- text-at [idx {:keys [start end]}]
  (let [line (nth (:lines idx) (:line start) "")]
    (subs line (min (count line) (:character start)) (min (count line) (:character end)))))

(defn- write-target
  "The text that writes a target spelled `s` where the target at `r` of `idx`
  is written: `@s`, or the keyword `:s` in medn (@lsp/source-range)."
  [idx r s]
  (str (if (str/starts-with? (text-at idx r) ":") ":" "@") s))

(defn- target-problems
  "Every target of `idx` that does not resolve: [target range resolution]."
  [idx workspace]
  (for [r (:refs idx)
        [t tr] (map vector (:targets r) (:target-ranges r))
        :let [res (resolve-target idx workspace t)]
        :when (not= :ok (:status res))]
    [t tr res]))

(defn- glued-reports
  "@analysis/report-glued: the glued names of `idx` that would resolve."
  [idx workspace]
  (filter #(= :ok (:status (resolve-target idx workspace (:target %)))) (:glued idx)))

(defn reports
  "What analysis reports for a document (@analysis/reporting):
  {:unresolved [target …] :ambiguous [target …] :glued [target …]}."
  [idx workspace]
  (let [ps (target-problems idx workspace)]
    {:unresolved (vec (for [[t _ res] ps :when (not= :ambiguous (:status res))] t))
     :ambiguous  (vec (for [[t _ res] ps :when (= :ambiguous (:status res))] t))
     :glued      (mapv :target (glued-reports idx workspace))}))

(defn diagnostics
  "@lsp/lsp-diagnostics, with @lsp/lsp-severity."
  [idx workspace]
  (let [lines (:lines idx)]
    (vec (concat
          (for [{:keys [line col message]} (:parser-diagnostics idx)]
            {:range {:start {:line line :character col}
                     :end   {:line line :character (max (inc col) (count (nth lines line "")))}}
             :severity 1 :source "medl" :message message})
          (for [[t tr res] (target-problems idx workspace)]
            {:range tr :source "medl"
             :severity (if (= :ambiguous (:status res)) 2 1)
             :message (if (= :ambiguous (:status res))
                        (str "ambiguous reference @" (spelling t) ": "
                             (str/join ", " (for [blk (:blocks res)]
                                              (if-let [s (shortest-spelling idx workspace blk)]
                                                (str "@" s)
                                                (str (str/join "/" (take-last 3 (:segs (index-of workspace (:uri blk)))))
                                                     (when (:id blk) (str "#" (name (:id blk)))))))))
                        (str "unresolved reference @" (spelling t)))})
          (for [{:keys [target range]} (glued-reports idx workspace)]
            {:range range :severity 4 :source "medl"
             :message (str "not a reference: an @ after a word is text; write [@" (spelling target) "]")})))))

(defn- same-range? [a b] (= (select-keys a [:start :end]) (select-keys b [:start :end])))

(defn code-actions
  "Quick fixes for the diagnostics of a `textDocument/codeAction` request:
  one per candidate of an ambiguous target that has a shortest spelling
  (@lsp/lsp-fix-ambiguous), and `[@name]` for a glued name (@lsp/lsp-fix-glued)."
  [idx workspace diags]
  (let [uri (:uri idx)
        fix (fn [d title rng text]
              {:title title :kind "quickfix" :diagnostics [d]
               :edit {:changes {uri [{:range rng :newText text}]}}})]
    (vec
     (for [d diags
           action (concat
                   (for [[_ tr res] (target-problems idx workspace)
                         :when (and (= :ambiguous (:status res)) (same-range? tr (:range d)))
                         blk (:blocks res)
                         :let [s (shortest-spelling idx workspace blk)]
                         :when s]
                     (fix d (str "Write @" s) tr (write-target idx tr s)))
                   (for [{:keys [target range]} (glued-reports idx workspace)
                         :when (same-range? range (:range d))]
                     (fix d (str "Write [@" (spelling target) "]") range (str "[@" (spelling target) "]"))))]
       action))))

;; --- rename (@lsp/rename) --------------------------------------------------------

(defn- renamed-workspace
  "`workspace` with the `:id` `id` of the document `uri` renamed to `new-id`."
  [workspace uri id new-id]
  (update-vals workspace
               (fn [entries]
                 (mapv (fn [e]
                         (if (= uri (:uri e))
                           (update-in e [:index :def-ranges]
                                      #(-> % (dissoc id) (assoc new-id (get % id))))
                           e))
                       entries))))

(defn- respell
  "`t` with its id part renamed: `a` → `z`, `doc/a` → `doc/z`."
  [t new-id]
  (if (namespace t) (keyword (namespace t) (name new-id)) new-id))

(defn rename
  "@lsp/lsp-rename: the changes {uri [edit …]} that rename the symbol at `pos`
  to `new-name`, so that every target that resolved to its block still does and
  no other target resolves differently; nil when @lsp/lsp-rename-refuse
  applies, or when no spelling keeps a target's resolution."
  [idx workspace pos new-name]
  (let [blk    (symbol-at idx workspace pos)
        new-id (keyword new-name)
        home   (some->> (:uri blk) (index-of workspace))]
    (when (and blk (:id blk) (not (contains? (:def-ranges home) new-id)))
      (let [ws'    (renamed-workspace workspace (:uri blk) (:id blk) new-id)
            blk'   (assoc blk :id new-id)
            idx'   (fn [index] (index-of ws' (:uri index)))
            edits  (for [[index t tr] (every-target workspace)
                         :let [before (resolve-target index workspace t)
                               mine?  (same-block? blk (:block before))
                               want   (if mine? blk' (:block before))
                               keep   (if mine? (respell t new-id) t)
                               after  (resolve-target (idx' index) ws' keep)]]
                     (cond
                       (and want (= :ok (:status after)) (same-block? want (:block after)))
                       (when mine? [(:uri index) {:range tr :newText (write-target index tr (spelling keep))}])
                       (and (not want) (= (:status before) (:status after))
                            (= (set (map (juxt :uri :id) (:blocks before)))
                               (set (map (juxt :uri :id) (:blocks after)))))
                       nil
                       :else
                       (if-let [s (and want (shortest-spelling (idx' index) ws' want))]
                         [(:uri index) {:range tr :newText (write-target index tr s)}]
                         ::refuse)))
            decl   (for [r (get (:def-ranges home) (:id blk))]
                     [(:uri blk) {:range r :newText (str (first (text-at home r)) new-name)}])]
        (when-not (some #{::refuse} edits)
          (reduce (fn [m [uri e]] (update m uri (fnil conj []) e))
                  {} (concat decl (remove nil? edits))))))))
