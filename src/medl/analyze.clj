;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.analyze
  "Analysis of medl documents (@analysis) and what the language server answers
  from it (@lsp).

  `resolve-workspace` is analysis as the specification states it: a workspace
  of documents, each with a first child `[:path p]`, given back with every
  reference marked with what it resolves to and every fault reported in place
  (@analysis/resolved-workspace). The language server reads the same
  resolution through a per-document index of the blocks @parser reads, found
  through the source ranges the parser leaves on them as metadata
  (@lsp/principles). Positions and ranges are the LSP's, counted from 0
  (@lsp/position)."
  (:require [clojure.string :as str]
            [medl.parser :as p]
            [medl.query :as q]))

;; ---------------------------------------------------------------------------
;; documents
;; ---------------------------------------------------------------------------

(defn basename [uri]
  (-> (str uri) (str/replace #"\\" "/") (str/split #"/") last (str/replace #"\.[^.]*$" "")))

(defn path-segs
  "Path segments of a document's path or uri — scheme and drive stripped,
  extension dropped: its folders, then its @analysis/document-name."
  [uri]
  (->> (-> (str uri) (str/replace #"\\" "/") (str/split #"/"))
       (remove str/blank?)
       (remove #(re-matches #"[A-Za-z][A-Za-z0-9+.-]*:" %))   ; file:
       (remove #(re-matches #"[A-Za-z]:" %))                   ; drive C:
       (mapv #(str/replace % #"\.[^.]*$" ""))))

(defn- block? [x] (and (vector? x) (keyword? (first x))))

(defn- name->kw
  "A reference name → its target keyword, as @parser reads it: `path/to/doc/id`
  keeps `doc/id`."
  [s]
  (if (str/includes? s "/")
    (let [segs (str/split s #"/")] (keyword (last (butlast segs)) (last segs)))
    (keyword s)))

(defn- spelling [kw] (if (namespace kw) (str (namespace kw) "/" (name kw)) (name kw)))

(defn- id-ranges
  "{id [range …]} of the `[:id k]` children of `b`, from where @parser read them."
  [b]
  (reduce (fn [m c]
            (if (and (block? c) (= :id (first c)) (keyword? (second c)))
              (update m (second c) (fnil conj []) (::p/range (meta c)))
              m))
          {} (q/children b)))

(defn doc-info
  "What resolution needs of one document: its path, path segments, and each of
  its blocks that carries an @analysis/id, with its ids, its first id, whether
  it is the document itself, and where each id was written."
  [path doc]
  (let [segs (path-segs path)]
    {:path path :segs segs :base (last segs)
     :blocks (vec (for [b (q/blocks doc)
                        :let [is (q/ids b)]
                        :when (seq is)]
                    {:ids (set is) :first (first is) :doc? (identical? b doc)
                     :id-ranges (id-ranges b)}))}))

;; ---------------------------------------------------------------------------
;; resolution (@analysis/resolution)
;; ---------------------------------------------------------------------------

(defn- dir-distance
  "@analysis/folder-distance between two folders, as segment vectors."
  [a b]
  (let [common (count (take-while (fn [[x y]] (= x y)) (map vector a b)))]
    (+ (- (count a) common) (- (count b) common))))

(defn- folder [info] (vec (butlast (:segs info))))

(defn- blocks-named
  "[info block] for each block of `info` of which `k` is an id."
  [info k]
  (for [b (:blocks info) :when (contains? (:ids b) k)] [info b]))

(defn- named-docs
  "The documents the namespace `ns*` names: `doc` by its name, `dir.doc` only
  those whose folder is named `dir` (@analysis/resolve-qualified)."
  [infos ns*]
  (let [parts (str/split ns* #"\.")
        base  (last parts)
        dir   (when (> (count parts) 1) (str/join "." (butlast parts)))]
    (filter #(and (= base (:base %))
                  (or (nil? dir) (= dir (last (folder %)))))
            infos)))

(defn- answer [cands]
  (case (count cands)
    0 {:status :unresolved :candidates []}
    1 {:status :ok :candidates (vec cands)}
    {:status :ambiguous :candidates (vec cands)}))

(defn resolve*
  "Resolve `target` from the document `from` against `infos` (each a
  `doc-info`): {:status :ok|:ambiguous|:unresolved, :candidates [[info block] …]},
  `block` nil for a document named by its @analysis/document-name. When the rule
  of @analysis/resolution that applies gives more than one candidate, the target
  does not resolve (@analysis/resolve-ambiguous)."
  [infos from target]
  (if-let [ns* (namespace target)]
    (answer (mapcat #(blocks-named % (keyword (name target))) (named-docs infos ns*)))
    (let [own (blocks-named from target)]
      (if (seq own)
        (answer own)
        (let [home   (folder from)
              others (for [info infos
                           :when (not= (:path info) (:path from))
                           c (blocks-named info target)]
                       [(dir-distance home (folder info)) c])]
          (if (seq others)
            (let [d (reduce min (map first others))]
              (answer (for [[dist c] others :when (= d dist)] c)))
            (answer (for [info infos :when (= (name target) (:base info))] [info nil]))))))))

(defn endpoint
  "The @analysis/endpoint of a candidate: `[p k]`, `k` the block's first id, or
  `[p]` for a document."
  [[info b]]
  (if (or (nil? b) (:doc? b)) [(:path info)] [(:path info) (:first b)]))

;; ---------------------------------------------------------------------------
;; the resolved workspace (@analysis/resolved-workspace)
;; ---------------------------------------------------------------------------

(defn- reference?
  "A @analysis/reference: a `:ref` block holding exactly one keyword child."
  [b]
  (and (= :ref (first b)) (= 1 (count (filter keyword? (rest b))))))

(defn- duplicate-ids
  "The ids that two or more of the blocks of `doc` share (@analysis/report-duplicate)."
  [doc]
  (->> (q/blocks doc)
       (mapcat (fn [b] (distinct (q/ids b))))
       frequencies
       (keep (fn [[k n]] (when (> n 1) k)))
       set))

(defn- sort-endpoints [es] (sort-by (fn [[p k]] [(str p) (if k (name k) "")]) es))

(defn- mark
  "The children analysis adds to a block: a reference's mark or its report
  (@analysis/resolved-mark, @analysis/resolve-ambiguous,
  @analysis/resolve-unresolved), then a duplicate's report."
  [infos from dups b]
  (concat
   (when (reference? b)
     (let [{:keys [status candidates]} (resolve* infos from (first (filter keyword? (rest b))))]
       (case status
         :ok         [(into [:resolved] (endpoint (first candidates)))]
         :ambiguous  [(into [:report :warning :ambiguous] (sort-endpoints (map endpoint candidates)))]
         :unresolved [[:report :error :unresolved]])))
   (when (some dups (q/ids b))
     [[:report :error :duplicate]])))

(defn- resolve-doc [infos info doc]
  (let [dups (duplicate-ids doc)
        walk (fn walk [b]
               (with-meta
                 (into (into [(first b)] (map #(if (block? %) (walk %) %) (rest b)))
                       (mark infos info dups b))
                 (meta b)))]
    (walk doc)))

(defn resolve-workspace
  "The @analysis/resolved-workspace of `docs`, documents each carrying a first
  child `[:path p]`: the same documents, in order, each reference holding
  `[:resolved & endpoint]` or a report, and each block that shares an id with
  another of its document an `[:report :error :duplicate]` (@analysis/resolved-only)."
  [docs]
  (let [infos (mapv #(doc-info (q/path %) %) docs)]
    (mapv (fn [info doc] (resolve-doc infos info doc)) infos docs)))

(defn glued-reports
  "@analysis/report-glued: of the glued names @parser reports (`glued`, {path
  [diagnostic …]}), those whose name would resolve from their document, given
  back with the severity `:warning`."
  [docs glued]
  (let [infos (mapv #(doc-info (q/path %) %) docs)
        by    (into {} (map (juxt :path identity) infos))]
    (vec (for [[path ds] glued
               :let [from (by path)]
               :when from
               d ds
               :when (= :ok (:status (resolve* infos from (name->kw (:data d)))))]
           (assoc d :severity :warning :path path)))))

;; ---------------------------------------------------------------------------
;; the language server's index
;; ---------------------------------------------------------------------------

(defn- lsp-range
  "A parser range [[line col] [line col]] as an LSP range."
  [[[l1 c1] [l2 c2]]]
  {:start {:line l1 :character c1} :end {:line l2 :character c2}})

(def ^:private doc-top {:start {:line 0 :character 0} :end {:line 0 :character 0}})

(defn- by-start [rs] (sort-by (juxt #(get-in % [:range :start :line]) #(get-in % [:range :start :character])) rs))

;; --- sections and symbols (@parser/source-range, @lsp/lsp-symbols) -------------

(defn- sec-range
  "A heading's `:sec` runs from its line to the line before the next heading at
  its level or above, or to the end of the document (@parser/source-range)."
  [{:keys [line level]} headings lines]
  (let [nxt (some (fn [h] (when (and (> (:line h) line) (<= (:level h) level)) (:line h)))
                  (sort-by :line headings))
        end (max line (dec (or nxt (count lines))))]
    {:start {:line line :character 0}
     :end   {:line end :character (count (nth lines end ""))}}))

(defn- first-id-range [b]
  (some (fn [c] (when (and (block? c) (= :id (first c))) (some-> (::p/range (meta c)) lsp-range)))
        (q/children b)))

(defn- block-range [b headings lines]
  (let [m (meta b)]
    (cond (::p/heading m) (sec-range (::p/heading m) headings lines)
          (::p/range m)   (lsp-range (::p/range m))
          :else           (first-id-range b))))

(def ^:private symbol-kind
  {:sec 3 :figure 23 :table 23 :code-block 15 :quote 10 :def 13 :req 13})

(defn- symbols-of
  "Document symbols for `b` and the blocks in it: a `:sec` holds the symbols
  of its content; any other block with an id is a symbol beside the symbols in
  it (@lsp/lsp-symbols)."
  [b headings lines]
  (if-not (block? b)
    []
    (let [tag  (first b)
          id   (q/id b)
          kids (mapcat #(symbols-of % headings lines) (q/child-blocks b))]
      (if (or (= :sec tag) id)
        (let [head  (q/head b)
              rng   (or (block-range b headings lines)
                        (some-> (meta head) ::p/range lsp-range)
                        doc-top)
              sel   (or (some-> (meta head) ::p/range lsp-range)
                        (first-id-range b)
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
  "What the language server needs of one document, read by @parser: its
  references, ids, sections, glued names, the parser's diagnostics, and its
  `doc-info` for resolution."
  [uri src]
  (let [{:keys [tree diagnostics titles]}
        (try (p/parse* src) (catch Exception _ {:tree [:doc] :diagnostics []}))
        lines    (vec (str/split-lines src))
        blocks   (q/blocks tree)
        headings (concat (keep #(::p/heading (meta %)) blocks)
                         (map (fn [l] {:line l :level 1}) titles))
        refs     (vec (by-start
                       (for [b blocks
                             :when (and (reference? b) (::p/range (meta b)))
                             :let [m (meta b), t (first (filter keyword? (rest b)))]]
                         {:targets [t]
                          :range (lsp-range (::p/range m))
                          :target-ranges [(lsp-range (or (first (::p/targets m)) (::p/range m)))]})))
        defs     (vec (by-start
                       (for [b blocks
                             [id rs] (id-ranges b)
                             r rs]
                         {:id id :tag (first b) :head (q/head-text b) :doc? (identical? b tree)
                          :range (if r (lsp-range r) doc-top)})))]
    {:uri uri :basename (basename uri) :segs (path-segs uri)
     :lines lines :refs refs :defs defs
     :info (doc-info uri tree)
     :def-ranges (reduce (fn [m {:keys [id range]}] (update m id (fnil conj []) range)) {} defs)
     :symbols (vec (mapcat #(symbols-of % headings lines) (q/child-blocks tree)))
     :secs (vec (for [b blocks :when (= :sec (first b)) :let [r (block-range b headings lines)] :when r] r))
     :glued (vec (for [{:keys [line col kind data]} diagnostics
                       :when (= :glued kind)]
                   {:target (name->kw data)
                    :range {:start {:line line :character col}
                            :end {:line line :character (+ col 1 (count data))}}}))
     :parser-diagnostics (filterv #(#{:error :warning} (:severity %)) diagnostics)
     :doc-title (q/head-text tree)}))

;; ---------------------------------------------------------------------------
;; resolution for the language server
;; ---------------------------------------------------------------------------

;; The workspace is `basename -> [{:uri :index} ...]`; a basename may hold more
;; than one document (same-named files in different folders).

(defn- all-docs [workspace] (mapcat val workspace))

(defn- infos-of [workspace] (map (comp :info :index) (all-docs workspace)))

(defn- index-of [workspace uri] (some #(when (= uri (:uri %)) (:index %)) (all-docs workspace)))

(defn- located
  "A candidate as the language server names it: {:uri :id :locations}, `:id`
  the id the target names it by, nil for a document."
  [[info b] k]
  (if (nil? b)
    {:uri (:path info) :id nil :locations [{:uri (:path info) :range doc-top}]}
    {:uri (:path info) :id k
     :locations (vec (for [r (get (:id-ranges b) k)]
                       {:uri (:path info) :range (if r (lsp-range r) doc-top)}))}))

(defn resolve-target
  "Resolve a target keyword from the document `idx` against `workspace`:
  {:status :ok|:ambiguous|:error, :target, :block {:uri :id}, :blocks,
  :locations}. `:id` is nil for a document."
  [idx workspace target]
  (let [{:keys [status candidates]} (resolve* (infos-of workspace) (:info idx) target)
        k      (keyword (name target))
        blocks (mapv #(located % k) candidates)]
    (case status
      :ok        {:status :ok :target target :block (first blocks) :locations (:locations (first blocks))}
      :ambiguous {:status :ambiguous :blocks blocks :candidates (count blocks)
                  :locations (vec (mapcat :locations blocks))}
      {:status :error})))

(defn- same-block? [a b] (and a b (= (:uri a) (:uri b)) (= (:id a) (:id b))))

(defn shortest-spelling
  "The @analysis/shortest-spelling of `blk` ({:uri :id}) from the document
  `idx`: its bare id, else `doc/id`, else `dir.doc/id`; nil when none resolves
  to it alone, as for a document."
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
  "[target range] of the @analysis/reference-target whose range holds `pos`."
  [idx pos]
  (some (fn [r] (some (fn [[t tr]] (when (in-range? tr pos) [t tr]))
                      (map vector (:targets r) (:target-ranges r))))
        (:refs idx)))

(defn- def-at [idx pos] (first (filter #(in-range? (:range %) pos) (:defs idx))))

(defn- symbol-at
  "The block a @lsp/symbol names: the id at `pos`, or what the target at `pos`
  resolves to."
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
  "@lsp/lsp-definition: where the target of the reference at `pos` resolves,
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
  its ids when `include-decl?`."
  [idx workspace pos include-decl?]
  (when-let [blk (symbol-at idx workspace pos)]
    (vec (concat
          (when (and include-decl? (:id blk))
            (for [r (get (:def-ranges (index-of workspace (:uri blk))) (:id blk))]
              {:uri (:uri blk) :range r}))
          (for [[index t tr] (every-target workspace)
                :when (same-block? blk (:block (resolve-target index workspace t)))]
            {:uri (:uri index) :range tr})))))

(defn- describe
  "A resolved block as hover shows it (@lsp/lsp-hover): its first head, else
  its first id, else its document's name, with its tag."
  [workspace {:keys [uri id]}]
  (let [index (index-of workspace uri)]
    (if id
      (let [d (first (filter #(= id (:id %)) (:defs index)))
            first-id (some #(when (contains? (:ids %) id) (:first %)) (:blocks (:info index)))]
        (str "**" (or (:head d) (some-> first-id name) (name id)) "** `" (:tag d) "`"))
      (str "**" (or (:doc-title index)
                    (some #(when (:doc? %) (some-> (:first %) name)) (:blocks (:info index)))
                    (:basename index))
           "** `:doc`"))))

(defn hover
  "@lsp/lsp-hover: for the target of the reference at `pos`, when it resolves,
  the first head of its block, else its first id or document name, with its tag."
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
                    (q/blocks tree))
          (inc at))))))

(defn completion
  "@lsp/lsp-completion: after an `@` read as a reference, every id of the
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
  is written: `@s`, or the keyword `:s` in medn (@parser/source-range)."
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

(defn- duplicates
  "[id range] for each id that two or more blocks of `idx` share, at each of
  its ranges (@analysis/report-duplicate)."
  [idx]
  (let [blocks (:blocks (:info idx))
        dup?   (fn [k] (< 1 (count (filter #(contains? (:ids %) k) blocks))))]
    (for [{:keys [id range]} (:defs idx) :when (dup? id)] [id range])))

(defn- glued-warnings
  "@analysis/report-glued: the glued names of `idx` that would resolve."
  [idx workspace]
  (filter #(= :ok (:status (resolve-target idx workspace (:target %)))) (:glued idx)))

(def ^:private lsp-severity {:error 1 :warning 2 :info 3})

(defn diagnostics
  "@lsp/lsp-diagnostics, with @lsp/lsp-severity: the parser's from `:warning`
  up, and each report of analysis at the target or id it concerns."
  [idx workspace]
  (let [lines (:lines idx)]
    (vec (concat
          (for [{:keys [line col severity kind data]} (:parser-diagnostics idx)]
            {:range {:start {:line line :character col}
                     :end   {:line line :character (max (inc col) (count (nth lines line "")))}}
             :severity (lsp-severity severity) :source "medl"
             :message (case kind
                        :unclosed (str "unclosed " data "; read as text")
                        (str data))})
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
          (for [[id r] (duplicates idx)]
            {:range r :source "medl" :severity 1
             :message (str "another block of this document carries the id :" (name id))})
          (for [{:keys [target range]} (glued-warnings idx workspace)]
            {:range range :severity 2 :source "medl"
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
                   (for [{:keys [target range]} (glued-warnings idx workspace)
                         :when (same-range? range (:range d))]
                     (fix d (str "Write [@" (spelling target) "]") range (str "[@" (spelling target) "]"))))]
       action))))

;; --- rename (@lsp/rename) --------------------------------------------------------

(defn- renamed-workspace
  "`workspace` with the id `id` of the document `uri` renamed to `new-id`."
  [workspace uri id new-id]
  (update-vals workspace
               (fn [entries]
                 (mapv (fn [e]
                         (if (= uri (:uri e))
                           (-> e
                               (update-in [:index :def-ranges] #(-> % (dissoc id) (assoc new-id (get % id))))
                               (update-in [:index :info :blocks]
                                          (fn [bs] (mapv (fn [b]
                                                           (if (contains? (:ids b) id)
                                                             (-> b
                                                                 (update :ids #(-> % (disj id) (conj new-id)))
                                                                 (update :first #(if (= % id) new-id %))
                                                                 (update :id-ranges #(-> % (dissoc id) (assoc new-id (get % id)))))
                                                             b))
                                                         bs))))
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
