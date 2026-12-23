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
  (@lsp/position).

  A document's blocks (@block/blocks-of) are numbered in the order
  `medl.query/blocks` gives them, the document itself 0; a block of the
  workspace is named by its document and that number, `{:uri :n}`, as two blocks
  of one document may share an id in different scopes (@analysis/scope)."
  (:require [clojure.string :as str]
            [medl.parser :as p]
            [medl.query :as q]))

;; ---------------------------------------------------------------------------
;; documents
;; ---------------------------------------------------------------------------

(defn- percent-decode [s]
  (try #?(:clj (java.net.URLDecoder/decode (str/replace s "+" "%2B") "UTF-8")
          :cljs (js/decodeURIComponent s))
       (catch #?(:clj Exception :cljs :default) _ s)))

(defn file-segs
  "The folders and file name of a document's path or `file:` uri, as the file
  system names them: scheme and drive stripped."
  [uri]
  (let [s (str uri)
        s (if (str/starts-with? s "file:") (percent-decode s) s)]
    (->> (str/split (str/replace s #"\\" "/") #"/")
         (remove #{""})
         (remove #(re-matches #"[A-Za-z][A-Za-z0-9+.-]*:" %))   ; file:
         (remove #(re-matches #"[A-Za-z]:" %))                   ; drive C:
         vec)))

(defn- path-name
  "The @analysis/path-name of a folder or, without its extension, of a file
  named `nm`: its @parser/edn-name, each run of whitespace written `-`."
  [nm]
  (->> (partition-by p/whitespace? (p/edn-name nm))
       (map #(if (p/whitespace? (first %)) "-" (apply str %)))
       (apply str)))

(defn path-segs
  "The @analysis/path-name|pl of a document's folders, then its
  @analysis/document-name, from its path or uri."
  [uri]
  (let [segs (file-segs uri)]
    (when (seq segs)
      (mapv path-name (conj (pop segs) (str/replace (peek segs) #"\.[^.]*$" ""))))))

(defn document-name
  "The @analysis/document-name of the document at path or uri `uri`."
  [uri]
  (last (path-segs uri)))

(defn- referable?
  "Is the name `n` @analysis/referable?"
  [n]
  (let [w (p/written-name n)
        t (keyword n)]
    (and (not (str/includes? n "."))
         (not (str/includes? n "/"))
         (or (p/reads-ref? (str "@" w) t) (p/reads-ref? (str "@[" w "]") t)))))

(defn- block? [x] (and (vector? x) (keyword? (first x))))

(defn lying
  "Every block of tag in `tags` that @block/lies-in `x`, in the order a walk
  meets them: in its children, in the collections among them, in the blocks
  that lie in it."
  [x tags]
  (let [out (volatile! (transient []))]
    ((fn walk [x]
       (cond (block? x) (do (when (tags (first x)) (vswap! out conj! x))
                            (run! walk (rest x)))
             (map? x)   (run! (fn [[k v]] (walk k) (walk v)) x)
             (coll? x)  (run! walk x)))
     x)
    (persistent! @out)))

(defn- finding?
  "Whether the block `x` has the shape of an @parser/error block or of an
  @analysis/report: an author may write either tag on a block of any shape."
  [[tag a b :as x]]
  (case tag
    :error  (and (= 3 (count x)) (block? a) (= :message (first a)) (= 2 (count a)) (string? b))
    :report (boolean (and (#{:error :warning} a) (keyword? b)))
    false))

(defn findings
  "The @parser/error blocks and @analysis/report|pl among the blocks of tag in
  `tags` that @block/lies-in `x`, in the order of `lying`."
  [x tags]
  (filterv finding? (lying x tags)))

(defn- spelling [kw] (if (namespace kw) (str (namespace kw) "/" (name kw)) (name kw)))

(defn- id-ranges
  "{id [range …]} of the `:id` children of `b` whose first child is a keyword
  without a namespace, from where @parser read them."
  [b]
  (reduce (fn [m c]
            (if (and (block? c) (= :id (first c)) (keyword? (second c)) (nil? (namespace (second c))))
              (update m (second c) (fnil conj []) (::p/range (meta c)))
              m))
          {} (q/children b)))

(defn- reference?
  "A @analysis/reference: a `:ref` block whose first child is a keyword."
  [b]
  (and (block? b) (= :ref (first b)) (keyword? (second b))))

(defn- target-of [r] (second r))

(defn- tag-filter-of
  "The @analysis/tag-filter of reference `r`: the keyword `t` of its first child
  `[:tag t]`, or nil."
  [r]
  (some (fn [c]
          (when (and (block? c) (= :tag (first c)) (= 2 (count c)) (keyword? (second c)))
            (second c)))
        (rest r)))

(defn- in-data
  "The places, nearest first, of a reference that stands in data rather than in
  @block/content, marked as such: it stands in the content of no `:use`
  (@analysis/resolve-use)."
  [enc]
  (vary-meta enc assoc ::in-data true))

(defn- scan
  "The blocks of `doc` (@block/blocks-of), numbered in order, each with the
  numbers of the blocks enclosing it, outermost first (@analysis/enclosing);
  and every @analysis/reference that @block/lies-in it, with the numbers of its
  enclosing blocks, nearest first:
  {:blocks [{:n :b :anc}] :refs [{:b :place}]}, both in the order a walk of the
  document meets them."
  [doc]
  (let [blocks (volatile! []) refs (volatile! [])]
    (letfn [(data [x anc]
              (cond
                (block? x) (do (when (reference? x) (vswap! refs conj {:b x :place (in-data (vec (rseq anc)))}))
                               (doseq [c (rest x)] (when (coll? c) (data c anc))))
                (map? x) (doseq [[k v] x] (data k anc) (data v anc))
                (coll? x) (doseq [c x] (data c anc))))
            (content [b anc]
              (let [n (count @blocks)]
                (vswap! blocks conj {:n n :b b :anc anc})
                (when (reference? b) (vswap! refs conj {:b b :place (vec (rseq anc))}))
                (let [anc' (conj anc n)]
                  (doseq [c (rest b)]
                    (cond (block? c) (content c anc')
                          (coll? c) (data c anc'))))))]
      (content doc [])
      {:blocks @blocks :refs @refs})))

(defn- use-refs
  "{n [{:target :enc} …]}: the references each block's `:use` children hold in
  their content, or in that of a reference group there, with the numbers of the
  blocks enclosing each, nearest first (@analysis/used)."
  [blocks]
  (let [tag (fn [n] (first (:b (nth blocks n))))]
    (reduce (fn [m {:keys [b anc]}]
              (let [[p g o] (rseq anc)
                    owner (cond (and p (= :use (tag p))) g
                                (and p g (= :refs (tag p)) (= :use (tag g))) o)]
                (if (and owner (reference? b))
                  (update m owner (fnil conj []) {:target (target-of b) :tag-filter (tag-filter-of b) :enc (vec (rseq anc))})
                  m)))
            {} blocks)))

(defn doc-info
  "What resolution needs of one document: its path, its folders as the file
  system names them and by their @analysis/path-name|pl, its name, and each
  of its blocks with its ids, the blocks enclosing it, its @analysis/scope,
  where each id was written, its range and its @analysis/endpoint."
  [path doc]
  (let [segs   (path-segs path)
        {:keys [blocks]} (scan doc)
        eps    (q/endpoints doc)
        ids    (mapv #(q/ids (:b %)) blocks)
        recs   (mapv (fn [{:keys [n b anc]} is e]
                       {:n n :tag (first b) :ids is :first (first is) :anc anc
                        :scope (or (last (filter #(seq (nth ids %)) anc)) 0)
                        :id-ranges (id-ranges b) :range (::p/range (meta b))
                        :head (q/head-text b) :endpoint e
                        :text-ranges (vec (keep #(when (and (block? %) (#{:p :list :code-block} (first %)))
                                                   (::p/range (meta %)))
                                                (q/children b)))})
                     blocks ids eps)]
    {:path path :segs segs :base (last segs)
     :folder (vec (butlast (file-segs path))) :folder-names (vec (butlast segs))
     :blocks recs
     :uses (use-refs blocks)
     :by-id (reduce (fn [m {:keys [n ids]}] (reduce #(update %1 %2 (fnil conj []) n) m (distinct ids))) {} recs)}))

(defn- doc-infos
  "The `doc-info` of each of `docs`, documents carrying a first child
  `[:path p]`, in order: each on a thread of its own, as many at once as there
  are cores."
  [docs]
  (vec (#?(:clj pmap :cljs map) #(doc-info (q/path %) %) docs)))

;; ---------------------------------------------------------------------------
;; resolution (@analysis/resolution)
;; ---------------------------------------------------------------------------

(defn- dir-distance
  "@analysis/folder-distance between two folders, as segment vectors."
  [a b]
  (let [common (count (take-while (fn [[x y]] (= x y)) (map vector a b)))]
    (+ (- (count a) common) (- (count b) common))))

(defn- rec [info n] (nth (:blocks info) n))

(defn- in-scope?
  "Is block `n` @analysis/in-scope of block `of`: inside it, and inside no block
  with an id inside it?"
  [info n of]
  (let [anc (:anc (rec info n))
        i   #?(:clj (.indexOf ^java.util.List anc of) :cljs (.indexOf anc of))]
    (and (not= n of) (<= 0 i)
         (every? #(empty? (:ids (rec info %))) (subvec anc (inc i))))))

(defn- inside? [info n of] (and (not= n of) (some #{of} (:anc (rec info n)))))

(defn- tag-ok?
  "Does block `n` of `info` pass @analysis/tag-filter `tf` (or is `tf` nil)?"
  [info n tf]
  (or (nil? tf) (= tf (:tag (rec info n)))))

(defn- lookup
  "@analysis/lookup of `k` in block `of`, narrowed by @analysis/tag-filter `tf`
  when non-nil (@analysis/resolve-tag): the blocks with that id in scope of it,
  or else every block with that id inside it, each scope staying as it is."
  ([info of k] (lookup info of k nil))
  ([info of k tf]
   (let [ns (filter #(tag-ok? info % tf) (get (:by-id info) k))]
     (or (seq (filter #(in-scope? info % of) ns))
         (seq (filter #(inside? info % of) ns))))))

(defn- own-lookup
  "@analysis/own-lookup of `k` in block `of`, narrowed by @analysis/tag-filter
  `tf` when non-nil (@analysis/resolve-tag): the block itself when it carries
  `k`, passes `tf`, and no block in scope of it does, and otherwise the
  @analysis/lookup of `k` in it."
  ([info of k] (own-lookup info of k nil))
  ([info of k tf]
   (let [ns (filter #(tag-ok? info % tf) (get (:by-id info) k))]
     (if (and (tag-ok? info of tf)
              (some #{k} (:ids (rec info of)))
              (not-any? #(in-scope? info % of) ns))
       [of]
       (lookup info of k tf)))))

(defn- use-place?
  "Does a reference whose enclosing blocks, nearest first, are `enc` stand in a
  `:use` child, or in a reference group there? It then resolves as though no
  block used another (@analysis/resolve-use)."
  [info [p g :as enc]]
  (let [tag #(:tag (rec info %))]
    (boolean (and (not (::in-data (meta enc)))
                  (or (and p (= :use (tag p))) (and p g (= :refs (tag p)) (= :use (tag g))))))))

(declare resolve*)

(defn- used
  "The @analysis/used blocks of block `n` of `info`, as candidates `[info m]`."
  [infos info n]
  (for [{:keys [target tag-filter enc]} (get (:uses info) n)
        :let [r (resolve* infos {:info info :enc enc} target tag-filter)]
        :when (= :ok (:status r))]
    (first (:candidates r))))

(defn- answer [cands]
  (let [cands (vec (distinct cands))]
    {:status (case (count cands) 0 :unresolved 1 :ok :ambiguous) :candidates cands}))

(defn indexed
  "`infos` as a vector that also finds, for an id, the documents whose blocks
  carry it, and for a name, the documents of that base name, each in the
  order of `infos`: resolution then reads only those, not every document.
  It resolves as `infos` does."
  [infos]
  (let [infos (vec infos)
        by    (fn [ks-of] (reduce (fn [m d] (reduce #(update %1 %2 (fnil conj []) d) m (ks-of d))) {} infos))]
    (with-meta infos {::by-id (by #(keys (:by-id %))) ::by-base (by #(vector (:base %)))})))

(defn- docs-with
  "The documents of `infos` (`indexed`) whose blocks carry the id `k`."
  [infos k]
  (get (::by-id (meta infos)) k))

(defn- docs-named
  "The documents of `infos` (`indexed`) whose base name is `nm`."
  [infos nm]
  (get (::by-base (meta infos)) nm))

(defn- named-docs
  "The documents a namespace names: `doc` by its name, `d1.d2.doc` only those
  whose folder has the path name `d2` in a folder with `d1`
  (@analysis/resolve-namespace-folder)."
  [infos ns*]
  (let [parts (str/split ns* #"\." -1)
        dirs  (vec (butlast parts))]
    (filter #(and (<= (count dirs) (count (:folder-names %)))
                  (= dirs (subvec (:folder-names %) (- (count (:folder-names %)) (count dirs)))))
            (docs-named infos (last parts)))))

(defn- nearest
  "Of `[info …]` pairs `[d x]`, those at the smallest @analysis/folder-distance
  from `from`."
  [from pairs]
  (when (seq pairs)
    (let [ds (map (fn [[i _]] (dir-distance (:folder from) (:folder i))) pairs)
          d  (reduce min ds)]
      (for [[pr dist] (map vector pairs ds) :when (= d dist)] pr))))

(defn- empty-segment? [nm] (some str/blank? (str/split nm #"\." -1)))

(defn resolve*
  "Resolve `target` from `place` ({:info :enc}, a document and the numbers of the
  blocks enclosing the reference there, nearest first) against `infos`, with
  optional @analysis/tag-filter `tf` (@analysis/resolve-tag):
  {:status :ok|:ambiguous|:unresolved, :candidates [[info n] …]}, `n` 0 for a
  document. `infos` is `indexed`."
  ([infos place target] (resolve* infos place target nil))
  ([infos {from :info enc :enc} target tf]
   (let [nm      (name target)
         ns*     (namespace target)
         doc-ok? (or (nil? tf) (= :doc tf))]
     (cond
       (empty-segment? nm) (answer [])                                    ; @analysis/resolve-path-empty

       (str/includes? nm ".")                                             ; @analysis/resolve-path
       (let [i   (str/last-index-of nm ".")
             pre (keyword ns* (subs nm 0 i))
             k   (keyword (subs nm (inc i)))
             r   (resolve* infos {:info from :enc enc} pre nil)]
         (answer (for [[info n] (:candidates r), m (lookup info n k tf)] [info m])))

       ns*                                                                ; @analysis/resolve-qualified
       (let [k     (keyword nm)
             docs  (named-docs infos ns*)
             found (nearest from (for [d docs :let [ns (own-lookup d 0 k tf)] :when ns] [d ns]))]
         (if (seq found)
           (answer (for [[d ns] found, n ns] [d n]))
           (answer (when (and doc-ok? (= nm (last (str/split ns* #"\.")))) ; @analysis/resolve-qualified-document
                     (for [[d] (nearest from (map vector docs docs))] [d 0])))))

       :else
       (let [k      target
             uses?  (not (use-place? from enc))
             lent-k (fn [of] (when uses? (seq (distinct (mapcat (fn [[i m]] (map (fn [x] [i x]) (own-lookup i m k tf)))
                                                                (used infos from of))))))]
         (or (some (fn [of]                                               ; @analysis/resolve-enclosing
                     (if-let [ns (seq (filter #(and (tag-ok? from % tf) (in-scope? from % of))
                                              (get (:by-id from) k)))]
                       (answer (map (fn [n] [from n]) ns))
                       (when (pos? of) (some-> (lent-k of) answer))))
                   enc)
             (when-let [ns (own-lookup from 0 k tf)]                      ; @analysis/resolve-local
               (answer (map (fn [n] [from n]) ns)))
             (some-> (lent-k 0) answer)                                   ; @analysis/resolve-use-document
             (let [found  (nearest from (concat                           ; @analysis/resolve-nearest
                                         (for [d (docs-with infos k)
                                               :when (not= (:path d) (:path from))
                                               :let [ns (own-lookup d 0 k tf)] :when ns]
                                           [d ns])
                                         (when doc-ok?
                                           (for [d (docs-named infos nm)] [d nil]))))
                   blocks (for [[d ns] found, n ns] [d n])]
               (answer (if (seq blocks) blocks (for [[d] found] [d 0]))))))))))

(defn endpoint
  "The @analysis/endpoint of a candidate `[info n]`."
  [[info n]]
  (:endpoint (rec info n)))

(defn- lex-compare
  "Item by item; a sequence before those it begins."
  [a b]
  (q/sequence-compare a b))

(defn- compare-endpoints
  "In @analysis/sequence-order, the path and the names of the ids, and of the
  tag after them, compared in @analysis/string-order, an id before a tag
  (@analysis/report-ambiguous)."
  [a b]
  (let [items (fn [e] (cons [0 (str (first e))] (map #(if (vector? %) [1 (spelling (second %))] [0 (name %)]) (rest e))))]
    (q/sequence-compare (fn [[k x] [l y]] (if (= k l) (q/string-compare x y) (compare k l))) (items a) (items b))))

(defn- sort-endpoints [es] (sort compare-endpoints es))

;; ---------------------------------------------------------------------------
;; the resolved workspace (@analysis/resolved-workspace)
;; ---------------------------------------------------------------------------

(defn- duplicates
  "{n [id …]}: the blocks that share an id with another block of the same
  @analysis/scope and tag, and those ids (@analysis/report-duplicate)."
  [info]
  (let [groups (group-by pop
                         (for [{:keys [n ids scope tag]} (:blocks info), k (distinct ids)] [scope tag k n]))]
    (reduce (fn [m [[_ _ k] xs]]
              (if (< 1 (count xs)) (reduce #(update %1 (peek %2) (fnil conj []) k) m xs) m))
            {} groups)))

(defn- reports
  "The reports analysis adds to block `n` of `info` after any mark: duplicate,
  unreferable id, unreferable document name (@analysis/reporting)."
  [info dups n]
  (concat
   (let [shared (set (get dups n))]
     (for [k (distinct (:ids (rec info n))) :when (shared k)] [:report :warning :duplicate k]))
   (for [k (distinct (:ids (rec info n))) :when (not (referable? (name k)))] [:report :warning :unreferable-id k])
   (when (and (zero? n) (not (referable? (str (:base info))))) [[:report :warning :unreferable-name]])))

(defn- ref-mark
  "A reference's mark or its report (@analysis/resolved-mark,
  @analysis/resolve-ambiguous, @analysis/resolve-unresolved)."
  [infos place r]
  (let [{:keys [status candidates]} (resolve* infos place (target-of r) (tag-filter-of r))]
    (case status
      :ok         [(into [:resolved] (endpoint (first candidates)))]
      :ambiguous  [(into [:report :error :ambiguous] (sort-endpoints (map endpoint candidates)))]
      :unresolved [[:report :error :unresolved]])))

(defn- resolve-doc
  "`doc` as analysis gives it back: walked as `scan` walks it, each reference
  marked and each block reported."
  [infos info doc]
  (let [dups (duplicates info)
        cnt  (volatile! 0)]
    (letfn [(with [b kids extra] (with-meta (into (into [(first b)] kids) extra) (meta b)))
            (data [x enc]
              (cond
                (block? x) (let [kids (mapv #(if (coll? %) (data % enc) %) (rest x))]
                             (with x kids (when (reference? x) (ref-mark infos {:info info :enc (in-data enc)} x))))
                (map? x) (with-meta (into {} (map (fn [[k v]] [(data k enc) (data v enc)]) x)) (meta x))
                (set? x) (with-meta (set (map #(data % enc) x)) (meta x))
                (seq? x) (with-meta (apply list (map #(data % enc) x)) (meta x))
                (vector? x) (with-meta (mapv #(data % enc) x) (meta x))
                :else x))
            (content [b anc]
              (let [n    @cnt
                    _    (vswap! cnt inc)
                    anc' (conj anc n)
                    enc  (vec (rseq anc'))
                    kids (mapv #(cond (block? %) (content % anc')
                                      (coll? %) (data % enc)
                                      :else %)
                               (rest b))]
                (let [extra (concat (when (reference? b) (ref-mark infos {:info info :enc (vec (rseq anc))} b))
                                    (reports info dups n))]
                  (cond-> (with b kids extra)
                    ;; how many children it had before: what follows, resolution added
                    (seq extra) (vary-meta assoc ::own (count kids))))))]
      (content doc []))))

(defn resolve-workspace
  "The @analysis/resolved-workspace of `docs`, documents each carrying a first
  child `[:path p]`: the same documents, in order, each reference holding
  `[:resolved & endpoint]` or a report, and each block its reports
  (@analysis/resolved-only).

  The result carries, as metadata, the `doc-info` of each of `docs` under
  `::infos`; a block it gave children carries, under `::own`, how many it had
  before. Neither is part of the value."
  [docs]
  (let [infos (indexed (doc-infos docs))]
    (with-meta (vec (#?(:clj pmap :cljs map) (fn [info doc] (resolve-doc infos info doc)) infos docs))
      {::infos infos})))

(defn- before? [a b] (or (< (:line a) (:line b)) (and (= (:line a) (:line b)) (<= (:character a) (:character b)))))

(defn- lsp-range
  "A parser range [[line col] [line col]] as an LSP range."
  [[[l1 c1] [l2 c2]]]
  {:start {:line l1 :character c1} :end {:line l2 :character c2}})

(defn- in-range?
  "Does `pos` lie in `r`? A position right after the range's last character
  counts, so a cursor at the end of a name is on it."
  [r pos]
  (and (before? (:start r) pos) (before? pos (:end r))))

(defn- enclosing-at
  "The numbers of the blocks of `info` whose range holds `pos`, nearest first,
  the document last: where a reference standing at `pos` would stand."
  [info pos]
  (let [holds (for [{:keys [n range]} (:blocks info)
                    :when (and (pos? n) range (in-range? (lsp-range range) pos))]
                n)]
    (vec (concat (sort-by #(- (count (:anc (rec info %)))) holds) [0]))))

;; ---------------------------------------------------------------------------
;; the language server's index
;; ---------------------------------------------------------------------------

(def ^:private doc-top {:start {:line 0 :character 0} :end {:line 0 :character 0}})

(defn start-of
  "The empty LSP range at the start of the parser range `r`, or at the start of
  the document when there is none."
  [r]
  (if-let [[[l c]] r]
    {:start {:line l :character c} :end {:line l :character c}}
    doc-top))

(defn- by-start [rs] (sort-by (juxt #(get-in % [:range :start :line]) #(get-in % [:range :start :character])) rs))

;; --- sections and symbols (@parser/source-range, @lsp/lsp-symbols) -------------

(defn- first-id-range [b]
  (some (fn [c] (when (and (block? c) (= :id (first c))) (some-> (::p/range (meta c)) lsp-range)))
        (q/children b)))

(defn- block-range [b]
  (or (some-> (or (::p/block-range (meta b)) (::p/range (meta b))) lsp-range) (first-id-range b)))

(def ^:private symbol-kind
  {:sec 3 :figure 23 :table 23 :code-block 15 :quote 10 :def 13 :req 13})

(defn- symbols-of
  "Document symbols for `b` and the blocks in it: a `:sec` holds the symbols
  of its content; any other block with an id is a symbol beside the symbols in
  it (@lsp/lsp-symbols)."
  [b]
  (if-not (block? b)
    []
    (let [tag  (first b)
          id   (q/id b)
          kids (mapcat symbols-of (q/child-blocks b))]
      (if (or (= :sec tag) id)
        (let [head  (q/head b)
              rng   (or (block-range b)
                        (some-> (meta head) ::p/range lsp-range)
                        doc-top)
              sel   (or (some-> (meta head) ::p/range lsp-range)
                        (first-id-range b)
                        rng)
              sym   {:name (or (q/head-text b) (some-> id name p/written-name) (name tag))
                     :kind (get symbol-kind tag 13)
                     :detail (str (name tag) (when id (str " :" (name id))))
                     :range rng :selectionRange sel}]
          (if (= :sec tag)
            [(assoc sym :children (vec kids))]
            (cons (assoc sym :children []) kids)))
        kids))))

;; --- segments (@analysis/segment) ----------------------------------------------

(defn- text-at [lines {:keys [start end]}]
  (let [line (nth lines (:line start) "")]
    (subs line (min (count line) (:character start)) (min (count line) (:character end)))))

(defn- segments
  "The @analysis/segment|pl of target `t` written over `tr`: {:prefix target
  :name s :written text :range r}, the first range with the `@` or `:` and the
  namespace. `:name` is the name in EDN, `:written` the characters that write
  it: they differ where an `@` writes a name that starts with a digit."
  [lines t tr]
  (let [nm      (name t)
        ns*     (namespace t)
        parts   (str/split nm #"\." -1)
        text    (text-at lines tr)
        sigil   (if (or (str/starts-with? text "@") (str/starts-with? text ":")) 1 0)
        slash   (when ns* (str/index-of text "/"))
        lead    (if slash (inc slash) sigil)
        written (subs text (min lead (count text)))
        wparts  (str/split written #"\." -1)]
    (if (or (not= (:line (:start tr)) (:line (:end tr)))
            (and ns* (not slash))
            (not= nm (if (str/starts-with? text ":") written (p/edn-name written))))
      [{:prefix t :name nm :written nm :last? true :range tr}]
      (let [l (:line (:start tr)) c0 (:character (:start tr))
            k (dec (count parts))]
        (loop [i 0, at (+ c0 lead), out []]
          (if (= i (count parts))
            out
            (let [w     (nth wparts i)
                  start (if (zero? i) c0 at)
                  end   (+ at (count w))]
              (recur (inc i) (inc end)
                     (conj out {:prefix (keyword ns* (str/join "." (take (inc i) parts)))
                                :name (nth parts i)
                                :written w
                                :last? (= i k)
                                :range {:start {:line l :character start} :end {:line l :character end}}})))))))))

;; --- the index -----------------------------------------------------------------

(defn- tag-ranges
  "[{:range :edn}] for each block of `tree` written as a @parser/bracket or
  read in @parser/medn, whose `[` stands at the start of its source range and
  is followed by its tag: the LSP range of the tag, and the EDN of the block
  as @parser compiles it (@lsp/lsp-hover-block)."
  [lines tree]
  (vec (for [b (q/blocks tree) :when (not (identical? b tree))
             :let [r (or (::p/block-range (meta b)) (::p/range (meta b)))]
             :when r
             :let [[line col] (first r)
                   text (nth lines line "")
                   tag  (pr-str (first b))
                   at   (when (= \[ (nth text col nil))
                          (let [j (loop [j (inc col)] (if (and (< j (count text)) (str/blank? (str (nth text j)))) (recur (inc j)) j))]
                            (when (and (str/starts-with? (subs text j) tag)
                                       (let [after (subs text (+ j (count tag)))
                                             c     (first after)]
                                         (or (nil? c) (str/blank? (str c)) (#{\[ \] \{ \} \( \) \" \; \,} c)
                                             (str/starts-with? after "::"))))
                              j)))]
             :when at]
         {:range (lsp-range [[line at] [line (+ at (count tag))]])
          :edn   (pr-str b)})))

(defn index
  "What the language server needs of one document, read by @parser: its
  references with their places and segments, ids, sections, its `:error`
  blocks, and its `doc-info` for resolution."
  [uri src]
  (let [{:keys [tree]}
        (try (p/parse* src) (catch #?(:clj Exception :cljs :default) _ {:tree [:doc]}))
        lines    (vec (str/split-lines src))
        info     (doc-info uri tree)
        refs     (vec (by-start
                       (for [{:keys [b place]} (:refs (scan tree))
                             :when (::p/range (meta b))
                             :let [m (meta b), t (target-of b)
                                   tr (lsp-range (or (first (::p/targets m)) (::p/range m)))]]
                         {:targets [t] :tag-filter (tag-filter-of b) :place place
                          :range (lsp-range (::p/range m))
                          :target-ranges [tr]
                          :segments (segments lines t tr)})))
        defs     (vec (by-start
                       (for [{:keys [n tag head id-ranges]} (:blocks info)
                             [id rs] id-ranges
                             r rs]
                         {:id id :n n :tag tag :head head :range (if r (lsp-range r) doc-top)})))]
    {:uri uri :document-name (document-name uri) :segs (path-segs uri) :file (file-segs uri)
     :lines lines :refs refs :defs defs :info info
     :tree tree
     :tag-ranges (tag-ranges lines tree)
     :symbols (vec (symbols-of tree))
     ;; every block of the document but the document itself, by its range
     :folds (vec (for [b (q/blocks tree) :when (not (identical? b tree))
                       :let [r (some-> (or (::p/block-range (meta b)) (::p/range (meta b))) lsp-range)]
                       :when r] r))
     :errors (vec (for [b (findings tree #{:error})]
                    {:range (start-of (::p/range (meta b)))
                     :message (str (second (second b)))}))
     :doc-title (q/head-text tree)}))

;; ---------------------------------------------------------------------------
;; resolution for the language server
;; ---------------------------------------------------------------------------

;; The workspace is `document-name -> [{:uri :index} ...]`; a name may hold more
;; than one document (same-named files in different folders).

(defn- all-docs [workspace] (mapcat val workspace))

;; What resolution reads of a workspace, built once for each workspace value:
;; a request computes many spellings and resolutions over the same one
;; (@lsp/lsp-completion), and the server builds a new value on every change.
(def ^:private workspace-cache (atom nil))

(defn- read-of [workspace]
  (let [[w r] @workspace-cache]
    (if (identical? w workspace)
      r
      (let [docs (all-docs workspace)
            r    {:infos (indexed (map (comp :info :index) docs))
                  :by-uri (into {} (map (juxt :uri :index)) (reverse docs))}]
        (reset! workspace-cache [workspace r])
        r))))

(defn- infos-of [workspace] (:infos (read-of workspace)))

(defn- index-of [workspace uri] (get (:by-uri (read-of workspace)) uri))

(defn- located
  "A candidate as the language server names it: {:uri :n :id :locations}, `:id`
  the id the target names it by, nil for a document."
  [[info n] k]
  (let [r (rec info n)]
    (if (and (zero? n) (not (contains? (set (:ids r)) k)))
      {:uri (:path info) :n 0 :id nil :locations [{:uri (:path info) :range doc-top}]}
      {:uri (:path info) :n n :id k
       :locations (vec (for [rg (get (:id-ranges r) k)]
                         {:uri (:path info) :range (if rg (lsp-range rg) doc-top)}))})))

(defn- place-of [idx enc] {:info (:info idx) :enc (or enc [0])})

(defn resolve-target
  "Resolve a target keyword from `place` (a reference's enclosing blocks in the
  document `idx`) against `workspace`, with optional @analysis/tag-filter `tf`:
  {:status :ok|:ambiguous|:error, :target, :block {:uri :n :id}, :blocks,
  :locations}. `:id` is nil for a document."
  ([idx workspace target] (resolve-target idx workspace target [0] nil))
  ([idx workspace target enc] (resolve-target idx workspace target enc nil))
  ([idx workspace target enc tf]
   (let [{:keys [status candidates]} (resolve* (infos-of workspace) (place-of idx enc) target tf)
         k      (keyword (last (str/split (name target) #"\.")))
         blocks (mapv #(located % k) candidates)]
     (case status
       :ok        {:status :ok :target target :block (first blocks) :locations (:locations (first blocks))}
       :ambiguous {:status :ambiguous :blocks blocks :candidates (count blocks)
                   :locations (vec (mapcat :locations blocks))}
       {:status :error}))))

(defn- same-block? [a b] (and a b (= (:uri a) (:uri b)) (= (:n a) (:n b))))

(declare compare-keys)

(defn- spellings-of
  "The @analysis/spelling|pl of block `n` of `info` by the name `k` (an id of
  it, or its document name), before resolving any: [{:kw :len :key}], lazily,
  in the order @analysis/spelling gives, fewest characters first. A path may
  take an id of any of the block's enclosing blocks, so the candidates are
  2^depth: they are made in order of length, best first, and a caller that
  stops at the first that resolves makes no more than it needs. Each set of
  path ids is reached once: from the ids chosen, ordered by length, add the next
  one, or put the next one in place of the last."
  [info n k]
  (let [r      (rec info n)
        path   (if (pos? n) (filterv #(seq (:ids (rec info %))) (:anc r)) [])
        items  (vec (sort-by :cost (for [[j m] (map-indexed vector path)
                                         i (distinct (:ids (rec info m)))
                                         :when (referable? (name i))]
                                     {:j j :id i :depth (count (:anc (rec info m))) :cost (inc (count (name i)))})))
        ;; each part of a namespace is referable (@analysis/spelling): a folder
        ;; that is not ends how far up the folders one can name
        folders (reverse (take-while referable? (reverse (:folder-names info))))
        nss    (vec (cons nil (when (referable? (str (:base info)))
                                (cons (:base info)
                                      (for [j (range 1 (inc (count folders)))]
                                        (str (str/join "." (take-last j folders)) "." (:base info)))))))
        length (fn [ns* chosen] (+ (count (name k)) (if ns* (inc (count ns*)) 0)
                                   (reduce + 0 (map #(:cost (items %)) chosen))))
        cand   (fn [ns* chosen]
                 (let [its (sort-by :j (map items chosen))]
                   ;; one id of each enclosing block at most
                   (when (= (count its) (count (distinct (map :j its))))
                     (let [names (conj (mapv :id its) k)
                           kw    (keyword ns* (str/join "." (map name names)))]
                       {:kw kw :len (count (spelling kw))
                        :key [(count names) (if ns* (count (str/split ns* #"\.")) 0) (mapv :depth its)]}))))
        kids   (fn [chosen]
                 (let [l (peek chosen), nx (if l (inc l) 0)]
                   (when (< nx (count items))
                     (cond-> [(conj chosen nx)] l (conj (conj (pop chosen) nx))))))
        entry  (fn [c ns* chosen] [(length ns* chosen) c ns* chosen])
        queue0 (into (sorted-set-by #(compare (subvec %1 0 2) (subvec %2 0 2)))
                     (map-indexed (fn [c ns*] (entry c ns* [])) nss))]
    (when (referable? (name k))
     ((fn step [queue c]
       (lazy-seq
        (when-let [[len] (first queue)]
          ;; all of one length, those its candidates add included, then in order
          (loop [q queue, c c, batch []]
            (let [[l _ ns* chosen :as e] (first q)]
              (if (and e (= l len))
                (let [[q c] (reduce (fn [[q c] ch] [(conj q (entry c ns* ch)) (inc c)])
                                    [(disj q e) c] (kids chosen))]
                  (recur q c (if-let [x (cand ns* chosen)] (conj batch x) batch)))
                (concat (sort compare-keys batch) (step q c))))))))
     queue0 (count nss)))))

(defn- spellings-by
  "`spellings-of` the block `blk` ({:uri :n}) of the language server's workspace."
  [workspace {:keys [uri n]} k]
  (spellings-of (:info (index-of workspace uri)) n k))

(defn- order-key [{:keys [len key]}] [len key])

(defn- compare-keys [a b]
  (let [[l1 [s1 n1 d1]] (order-key a) [l2 [s2 n2 d2]] (order-key b)
        c (compare [l1 s1 n1] [l2 s2 n2])]
    (if (zero? c) (lex-compare d1 d2) c)))

(defn shortest-spellings
  "The @analysis/shortest-spelling|pl of `blk` ({:uri :n}) by `k`, from `enc` in
  `idx`: the fewest characters, first in the order of @analysis/spelling,
  several when that order does not tell them apart. With `pred`, only the
  spellings it accepts count; with `tf`, resolved under that @analysis/tag-filter,
  written there; without, a block that no target alone names is spelled after
  its tag, `t::m`."
  ([idx workspace blk k enc] (shortest-spellings idx workspace blk k enc (constantly true) nil))
  ([idx workspace blk k enc pred] (shortest-spellings idx workspace blk k enc pred nil))
  ([idx workspace blk k enc pred tf]
   (let [cands (filter #(pred (:kw %)) (spellings-by workspace blk k))
         under (fn [tf pre]
                 (let [ok?  (fn [{:keys [kw]}]
                              (let [r (resolve-target idx workspace kw enc tf)]
                                (and (= :ok (:status r)) (same-block? blk (:block r)))))
                       best (some #(when (ok? %) %) cands)]
                   (when best
                     (vec (for [c (take-while #(not (pos? (compare-keys % best))) cands)
                                :when (zero? (compare-keys c best)) :when (ok? c)]
                            (str pre (spelling (:kw c))))))))]
     (or (under tf "")
         (when-not tf
           (let [t (:tag (rec (:info (index-of workspace (:uri blk))) (:n blk)))]
             (under t (str (spelling t) "::"))))))))

(defn- spelled-parts
  "[tag target] of a spelling `t::m` or `m`: \"t::\" or \"\", and `m`."
  [s]
  (if-let [i (str/index-of s "::")] [(subs s 0 (+ i 2)) (subs s (+ i 2))] ["" s]))

(defn- spelled-kw
  "The target of a spelling, without its tag."
  [s]
  (keyword (second (spelled-parts s))))

(defn- written-spelling
  "A spelling with its names as @lsp/lsp-written-name writes them."
  [s]
  (let [[t m] (spelled-parts s)] (str t (p/written-target m))))

(defn block-spelling
  "The target of a block reference of block `n` of `info`, from `place`
  ({:info :enc}) against `infos` (`indexed`): the first of its
  @analysis/shortest-spelling|pl, by its ids in order and then, for a
  document, its document name; or else its first id, or the document name."
  [infos place info n]
  (let [r      (rec info n)
        names  (cond-> (vec (distinct (:ids r))) (zero? n) (conj (keyword (:base info))))
        ok?    (fn [{:keys [kw]}]
                 (let [{:keys [status candidates]} (resolve* infos place kw)
                       [i m] (first candidates)]
                   (and (= :ok status) (= (:path i) (:path info)) (= m n))))
        ;; the spellings of each name, in order, merged into one order
        cands  ((fn merge* [seqs]
                  (lazy-seq
                   (when-let [seqs (seq (filter seq seqs))]
                     (let [m (reduce #(if (pos? (compare-keys (first %1) (first %2))) %2 %1) seqs)]
                       (cons (first m) (merge* (map #(if (identical? % m) (rest %) %) seqs)))))))
                (for [[order k] (map-indexed vector names)] (map #(assoc % :order order) (spellings-of info n k))))
        best   (first (filter ok? cands))]
    (if best
      ;; the spellings as short as the best come right after it: resolve no further
      (:kw (first (sort-by :order (filter ok? (take-while #(not (pos? (compare-keys % best))) cands)))))
      (or (first (:ids r)) (keyword (:base info))))))

(defn- name-of
  "The name `blk` ({:uri :n :id}) is spelled by: its id, or its document name."
  [workspace {:keys [uri id]}]
  (or id (keyword (:document-name (index-of workspace uri)))))

;; ---------------------------------------------------------------------------
;; positions (@lsp/lsp-reading)
;; ---------------------------------------------------------------------------

(defn- ref-at
  "The innermost reference whose range holds `pos` (@lsp/lsp-hover): the
  references are in the order their ranges start."
  [idx pos]
  (last (filter #(in-range? (:range %) pos) (:refs idx))))

(defn- segment-at
  "[reference segment] of the @analysis/segment whose range holds `pos`."
  [idx pos]
  (some (fn [r] (some (fn [s] (when (in-range? (:range s) pos) [r s])) (:segments r))) (:refs idx)))

(defn- def-at [idx pos] (first (filter #(in-range? (:range %) pos) (:defs idx))))

(defn- seg-tf [r s] (when (:last? s) (:tag-filter r)))

(defn- segment-target
  "What segment `s` of reference `r` of `idx` names, as `resolve-target` gives
  it: of several candidates, the one in whose @analysis/lookup the block the
  next segment names lies, when there is one such (@analysis/segment)."
  [idx workspace r s]
  (let [res (resolve-target idx workspace (:prefix s) (:place r) (seg-tf r s))
        nxt (second (drop-while #(not= (:prefix s) (:prefix %)) (:segments r)))]
    (or (when (and nxt (= :ambiguous (:status res)))
          (when-let [{:keys [uri n]} (:block (segment-target idx workspace r nxt))]
            (let [k    (keyword (:name nxt))
                  thru (filter #(and (= uri (:uri %))
                                     (some #{n} (lookup (:info (index-of workspace uri)) (:n %) k (seg-tf r nxt))))
                               (:blocks res))]
              (when (= 1 (count thru))
                {:status :ok :target (:prefix s) :block (first thru) :locations (:locations (first thru))}))))
        res)))

(defn- symbol-at
  "The block a @lsp/symbol names: the id at `pos`, or what the segment at `pos`
  names."
  [idx workspace pos]
  (if-let [d (def-at idx pos)]
    {:uri (:uri idx) :n (:n d) :id (:id d)}
    (when-let [[r s] (segment-at idx pos)]
      (let [res (segment-target idx workspace r s)]
        (when (= :ok (:status res)) (:block res))))))

;; ---------------------------------------------------------------------------
;; LSP requests
;; ---------------------------------------------------------------------------

(defn- at-reference
  "What a request at `pos` on a reference asks about, as `resolve-target` gives
  it: what the segment there names, or the whole target off its segments."
  [idx workspace pos]
  (if-let [[r s] (segment-at idx pos)]
    (segment-target idx workspace r s)
    (when-let [r (ref-at idx pos)]
      (resolve-target idx workspace (first (:targets r)) (:place r) (:tag-filter r)))))

(defn definition
  "@lsp/lsp-definition: where what the segment at `pos` names, or the target of
  the reference there, resolves; every candidate of an ambiguous one."
  [idx workspace pos]
  (when-let [res (at-reference idx workspace pos)]
    (vec (:locations res))))

(defn- every-segment
  "[doc-index ref segment] for every segment of the workspace."
  [workspace]
  (for [{:keys [index]} (all-docs workspace)
        r (:refs index)
        s (:segments r)]
    [index r s]))

(defn references
  "@lsp/lsp-references: every segment that names the symbol's block, and its
  ids when `include-decl?`."
  [idx workspace pos include-decl?]
  (when-let [blk (symbol-at idx workspace pos)]
    (vec (concat
          (when include-decl?
            (let [r (rec (:info (index-of workspace (:uri blk))) (:n blk))]
              (for [[_ rs] (:id-ranges r), rg rs]
                {:uri (:uri blk) :range (if rg (lsp-range rg) doc-top)})))
          (for [[index r s] (every-segment workspace)
                :when (same-block? blk (:block (segment-target index workspace r s)))]
            {:uri (:uri index) :range (:range s)})))))

(defn- describe
  "A resolved block as hover shows it (@lsp/lsp-hover): its first head, else
  its first id, else its document's name, with its tag."
  [workspace {:keys [uri n]}]
  (let [index (index-of workspace uri)
        r     (rec (:info index) n)]
    (if (pos? n)
      (str "**" (or (:head r) (some-> (:first r) name p/written-name)) "** `" (:tag r) "`")
      (str "**" (or (:doc-title index) (some-> (:first r) name p/written-name)
                    (p/written-name (:document-name index)))
           "** `:doc`"))))

;; @lsp/lsp-hover-text
(defn- range-text
  "The text of parser range `[[l1 c1] [l2 c2]]` of `lines`, lines joined by \n."
  [lines [[l1 c1] [l2 c2]]]
  (let [at (fn [l] (nth lines l ""))]
    (if (= l1 l2)
      (subs (at l1) (min c1 (count (at l1))) (min c2 (count (at l1))))
      (str/join "\n" (concat [(subs (at l1) (min c1 (count (at l1))))]
                             (map at (range (inc l1) l2))
                             [(subs (at l2) 0 (min c2 (count (at l2))))])))))

(defn- indentation [line] (- (count line) (count (str/triml line))))

(defn- body-text
  "The text of the :p, :list and :code-block children of block `n` of `index`,
  in order, less the indentation of the body of the block: the least
  indentation of its non-blank lines after the first. Nil when it has none."
  [index n]
  (let [r     (rec (:info index) n)
        lines (:lines index)
        rgs   (:text-ranges r)]
    (when (and (pos? n) (seq rgs))
      (let [[[l1] [l2]] (:range r)
            rest-lines  (remove str/blank? (map #(nth lines % "") (range (inc l1) (inc l2))))
            ind         (if (seq rest-lines) (apply min (map indentation rest-lines)) 0)
            strip       (fn [line] (subs line (min ind (indentation line))))
            dedent      (fn [t] (let [[f & more] (str/split t #"\n" -1)]
                                 (str/join "\n" (cons f (map strip more)))))]
        (str/join "\n\n" (map #(dedent (range-text lines %)) rgs))))))

(defn hover
  "@lsp/lsp-hover: for what the segment at `pos` names, or the target of the
  innermost reference there, when it resolves, the first head of its block,
  else its first id or document name, with its tag. With `:hover-block` set,
  at no reference, the EDN of the block whose tag the position lies in
  (@lsp/lsp-hover-block)."
  ([idx workspace pos] (hover idx workspace pos {}))
  ([idx workspace pos {:keys [hover-block]}]
   (if-let [res (at-reference idx workspace pos)]
     (when (= :ok (:status res))
       (let [{:keys [uri n] :as blk} (:block res)
             body (body-text (index-of workspace uri) n)]
         {:contents {:kind "markdown"
                     :value (str (describe workspace blk) (when body (str "\n\n" body)))}}))
     (when hover-block
       (when-let [{:keys [edn]} (some #(when (in-range? (:range %) pos) %) (:tag-ranges idx))]
         {:contents {:kind "markdown" :value (str "```edn\n" edn "\n```")}})))))

(defn document-symbols [idx] (:symbols idx))

(defn folding-ranges
  "@lsp/lsp-folding: one range for each block over more than one line."
  [idx]
  (vec (for [{:keys [start end]} (:folds idx)
             :when (> (:line end) (:line start))]
         {:startLine (:line start) :endLine (:line end) :kind "region"})))

(defn- target-ctx
  "How a reference's target at `tr` in `idx` is written: {:form :kw|:bare|:bare-tag|:bracket|:bracket-tag :prefix str}.
  `:prefix` is `\"t::\"` when the target follows a `t::` of @parser/ref-tag."
  [idx r tr]
  (let [text (text-at (:lines idx) tr)]
    (cond
      (str/starts-with? text ":") {:form :kw}
      (str/starts-with? text "@") {:form :bare}
      :else
      (let [line  (nth (:lines idx) (:line (:start tr)) "")
            col   (:character (:start tr))
            pre   (subs line 0 (min col (count line)))
            tag-m (re-find #"([A-Za-z0-9.*+!\-_?$%&=<>:#/]+::)$" pre)]
        (if-let [tag-pre (second tag-m)]
          (let [tcol (- col (count tag-pre))
                bare? (and (pos? tcol) (= \@ (nth line (dec tcol))))]
            {:form (if bare? :bare-tag :bracket-tag) :prefix tag-pre})
          {:form :bracket})))))

(defn- write-target
  "The text that writes a target spelled `s` in context `ctx`, its names, other
  than in a keyword, as @lsp/lsp-written-name writes them."
  [{:keys [form]} s]
  (case form
    :kw   (str ":" s)
    :bare (str "@" (written-spelling s))
    (written-spelling s)))

(defn- writes?
  "Does `text`, written for a target in context `ctx`, give the target `kw`? A
  bare `@name` or `@t::name` leaves trailing punctuation as text, `@[…]` reads
  `mailto:` as a URL, and a keyword holds no tag."
  [{:keys [form prefix]} text kw]
  (case form
    :kw          (not (str/includes? text "::"))
    :bare        (p/reads-ref? text kw)
    :bare-tag    (p/reads-ref? (str "@" prefix text) kw)
    :bracket-tag (p/reads-ref? (str "@[" prefix text "]") kw)
    :bracket     (p/reads-ref? (str "@[" text "]") kw)))

(defn- put
  "`text`, which writes a target in context `ctx`, as the server puts it there: itself, or with its name in `[…]` where a
  bare `@name` right after an `@` does not give the target
  (@lsp/lsp-written-target); nil when neither is read as `kw`
  (@lsp/offered-spelling)."
  [{:keys [form] :as ctx} text kw]
  (some #(when (writes? (if (and (= :bare form) (str/starts-with? % "@["))
                          {:form :bare}
                          ctx)
                        % kw)
           %)
        (cons text (when (= :bare form) [(str "@[" (subs text 1) "]")]))))

(defn- ref-context
  "The column where the target typed before `pos` starts, its context
  (`target-ctx` shape) and its @analysis/tag-filter, when @parser would read it
  as a reference: after an `@`, where an item of `@[…]` starts, its `]` written
  or not, or after the `t::` of @parser/ref-tag in either (@lsp/lsp-completion);
  nil otherwise."
  [idx pos]
  (let [lines  (:lines idx)
        line   (nth lines (:line pos) "")
        ch     (min (count line) (:character pos))
        before (subs line 0 ch)
        after  (subs line ch)
        reads  (fn [line' from]
                 (let [src  (str/join "\n" (assoc (if (< (:line pos) (count lines)) lines (conj lines "")) (:line pos) line'))
                       tree (:tree (p/parse* src))]
                   (some #(when (and (= :ref (first (:b %)))
                                     (some (fn [[start]] (= [(:line pos) from] start)) (::p/targets (meta (:b %)))))
                            {:tf (tag-filter-of (:b %))})
                         (:refs (scan tree)))))]
    (or (when-let [[_ tag-pre typed] (re-find #"(?<!\[)@([A-Za-z0-9.*+!\-_?$%&=<>:#/]+::)([A-Za-z0-9/_.*+!\-?$%&=<>:#]*)$" before)]
          (let [from (- ch (count typed))]
            (when-let [{:keys [tf]} (reads (str before "x" after) from)]
              [from {:form :bare-tag :prefix tag-pre} tf])))
        (when-let [typed (second (re-find #"(?<!\[)@([A-Za-z0-9/_.:*-]*)$" before))]
          (let [from (- ch (count typed))]
            ;; a bare target's range starts at its `@` (@parser/source-range)
            (when-let [{:keys [tf]} (reads (str before "x" after) (dec from))]
              [from {:form :bare} tf])))
        (when-let [[_ tag-pre typed] (re-find #"@\[(?:[^\[\]]*\s)?([A-Za-z0-9.*+!\-_?$%&=<>:#/]+::)([A-Za-z0-9/_.*+!\-?$%&=<>:#]*)$" before)]
          (let [from   (- ch (count typed))
                closed (if (re-find #"^[^\[\]]*\]" after) after (str "]" after))]
            (when-let [{:keys [tf]} (reads (str before "x" closed) from)]
              [from {:form :bracket-tag :prefix tag-pre} tf])))
        (when-let [typed (second (re-find #"@\[(?:[^\[\]]*\s)?([A-Za-z0-9/_.:*-]*)$" before))]
          (let [from   (- ch (count typed))
                closed (if (re-find #"^[^\[\]]*\]" after) after (str "]" after))]
            (when-let [{:keys [tf]} (reads (str before "x" closed) from)]
              [from {:form :bracket} tf]))))))

(defn completion
  "@lsp/lsp-completion: after an `@` read as a reference, or after `t::`, every
  id of the workspace with an @lsp/offered-spelling where the target stands,
  once for each, or those of its spellings with a namespace when `{:ref-style
  \"qualified\"}` (@lsp/lsp-completion-qualified)."
  ([idx workspace pos] (completion idx workspace pos {}))
  ([idx workspace pos opts]
   (when-let [[from ctx tf] (ref-context idx pos)]
     (let [rng  {:start {:line (:line pos) :character from} :end pos}
           enc  (enclosing-at (:info idx) pos)
           qual (= "qualified" (:ref-style opts))
           drop-sigil (if (= :bare (:form ctx)) 1 0)]
       (vec (distinct
             (for [{:keys [uri index]} (all-docs workspace)
                   {:keys [id n tag head]} (:defs index)
                   :when (or (nil? tf) (= tag tf))
                   :let [blk {:uri uri :n n :id id}
                         ss  (or (when qual (shortest-spellings idx workspace blk id enc #(some? (namespace %)) tf))
                                 (shortest-spellings idx workspace blk id enc (constantly true) tf))]
                   s ss
                   :let [written (write-target ctx s)
                         text    (put ctx written (spelled-kw s))]
                   :when text
                   ;; for a bare `@`, the range starts after the `@`, which stays
                   :let [text (subs text drop-sigil)
                         typed (subs written drop-sigil)]]
               (cond-> {:label text :kind 18 :detail (str (name tag) (when head (str " " head)))
                        :textEdit {:range rng :newText text}}
                 ;; an editor filters by what stands in the range, the name typed
                 (not= text typed) (assoc :filterText typed)))))))))

;; --- diagnostics and fixes (@lsp/diagnostics, @lsp/code-actions) ---------------

(defn- target-problems
  "Every target of `idx` that does not resolve: [target range resolution ref]."
  [idx workspace]
  (for [r (:refs idx)
        [t tr] (map vector (:targets r) (:target-ranges r))
        :let [res (resolve-target idx workspace t (:place r) (:tag-filter r))]
        :when (not= :ok (:status res))]
    [t tr res r]))

(def ^:private lsp-severity {:error 1 :warning 2})

(defn diagnostics-alone
  "@lsp/lsp-diagnostics-alone: one error at the start of each `:error` block
  (@lsp/lsp-diagnostic-block) of the document `idx`, read by @parser alone."
  [idx]
  (vec (for [{:keys [range message]} (:errors idx)]
         {:range range :severity (lsp-severity :error) :source "medl" :message message})))

(defn diagnostics
  "@lsp/lsp-diagnostics, with @lsp/lsp-severity: a diagnostic for each `:error`
  block of the document `idx` and each report of analysis on it, at the
  target (@lsp/lsp-diagnostic-reference) or id (@lsp/lsp-diagnostic-id) it
  concerns, or at the start of the block that holds it."
  [idx workspace]
  (let [info  (:info idx)
        dups  (duplicates info)]
    (vec (concat
          (diagnostics-alone idx)
          (for [[t tr res r] (target-problems idx workspace)
                :let [pre (str "@" (when-let [tf (:tag-filter r)] (str (spelling tf) "::")))]]
            {:range tr :source "medl"
             :severity (lsp-severity :error)
             :message (if (= :ambiguous (:status res))
                        (str "ambiguous reference " pre (p/written-target (spelling t)) ": "
                             (str/join ", " (for [blk (:blocks res)]
                                              (if-let [ss (shortest-spellings idx workspace blk (name-of workspace blk) (:place r) (constantly true)
                                                                              (:tag-filter r))]
                                                (str/join " or " (map #(str pre (written-spelling %)) ss))
                                                (str (str/join "/" (map p/written-name (take-last 3 (:segs (index-of workspace (:uri blk))))))
                                                     (when (:id blk) (str "::" (p/written-name (name (:id blk))))))))))
                        (str "unresolved reference " pre (p/written-target (spelling t))))})
          (for [[n ks] dups, k (distinct ks)
                :let [rg (first (get (:id-ranges (rec info n)) k))]]
            {:range (if rg (lsp-range rg) doc-top) :source "medl" :severity (lsp-severity :warning)
             :message (str "another `:" (spelling (:tag (rec info n))) "` in the same scope carries the id :" (name k))})
          (for [{:keys [ids id-ranges]} (:blocks info), k (distinct ids) :when (not (referable? (name k)))
                :let [rg (first (get id-ranges k))]]
            {:range (if rg (lsp-range rg) doc-top) :source "medl" :severity (lsp-severity :warning)
             :message (str "no `@` can name the id :" (name k))})
          (when-not (referable? (str (:base info)))
            [{:range (start-of (:range (rec info 0))) :source "medl" :severity (lsp-severity :warning)
              :message (str "no `@` can name the document " (p/written-name (str (:base info))))}])))))

(defn- same-range? [a b] (= (select-keys a [:start :end]) (select-keys b [:start :end])))

(defn code-actions
  "Quick fixes for the diagnostics of a `textDocument/codeAction` request: one
  per shortest spelling of each candidate of an ambiguous target
  (@lsp/lsp-fix-ambiguous)."
  [idx workspace diags]
  (let [uri (:uri idx)
        fix (fn [d title rng text]
              {:title title :kind "quickfix" :diagnostics [d]
               :edit {:changes {uri [{:range rng :newText text}]}}})]
    (vec
     (for [d diags
           [t tr res r] (target-problems idx workspace)
           :when (and (= :ambiguous (:status res)) (same-range? tr (:range d)))
           :let [ctx (target-ctx idx r tr)]
           blk (:blocks res)
           s (shortest-spellings idx workspace blk (name-of workspace blk) (:place r) (constantly true) (:tag-filter r))
           :let [new (put ctx (write-target ctx s) (spelled-kw s))]
           :when new]
       (fix d (str "Write @" (written-spelling s)) tr new)))))

;; --- rename (@lsp/rename) --------------------------------------------------------

(defn- edit-lines
  "`lines` with each edit {:range :newText} applied; the edits lie on single
  lines and do not overlap."
  [lines edits]
  (reduce (fn [ls {{:keys [start end]} :range text :newText}]
            (let [l (nth ls (:line start) "")]
              (assoc ls (:line start) (str (subs l 0 (:character start)) text (subs l (:character end))))))
          lines
          (sort-by (comp - :character :start :range) edits)))

(defn- outcome
  "A resolution as rename compares it: its status and candidate blocks."
  [res]
  [(:status res) (set (map (juxt :uri :n) (if (:block res) [(:block res)] (:blocks res))))])

(defn- reindexed
  "`workspace` with each document that `edits` ([uri edit] …) change read again."
  [workspace edits]
  (let [by-uri (group-by first edits)]
    (update-vals workspace
                 (fn [es]
                   (mapv (fn [{:keys [uri] doc :index :as e}]
                           (if-let [mine (get by-uri uri)]
                             (assoc e :index (index uri (str/join "\n" (edit-lines (:lines doc) (map second mine)))))
                             e))
                         es)))))

(defn- renamed
  "The text of the target over `tr` of `idx`, the written name of each of its
  `segments` numbered in `idxs` replaced by `new-name`, the new name in EDN,
  the rest as its author wrote it."
  [idx tr segments idxs new-name]
  (let [text (text-at (:lines idx) tr)
        c0   (:character (:start tr))
        w    (if (str/starts-with? text ":") new-name (p/written-name new-name))]
    (reduce (fn [s i]
              (let [{:keys [written range]} (nth segments i)
                    e (- (:character (:end range)) c0)]
                (str (subs s 0 (- e (count written))) w (subs s e))))
            text
            (sort > idxs))))

(defn rename
  "@lsp/lsp-rename: the changes {uri [edit …]} that rename the symbol at `pos`
  to the @parser/edn-name of `new-name`, so that, in the workspace the rename leaves, every target
  resolves as it did and no segment names the renamed block by the old name;
  nil when @lsp/lsp-rename-refuse applies, or when no spelling keeps a target's
  resolution."
  [idx workspace pos new-name]
  (let [blk    (symbol-at idx workspace pos)
        new-name (p/edn-name (str new-name))
        new-id (keyword new-name)
        home   (some->> (:uri blk) (index-of workspace))
        info   (:info home)
        brec   (some->> (:n blk) (rec info))]
    (when (and blk (:id blk) (referable? new-name)
               (not-any? #(and (not= (:n blk) %) (= ((juxt :scope :tag) brec) ((juxt :scope :tag) (rec info %))))
                         (get (:by-id info) new-id)))
      (let [decl   (vec
                    (for [rg (get (:id-ranges brec) (:id blk)) :when rg
                          :let [lr  (lsp-range rg)
                                txt (text-at (:lines home) lr)
                                dc? (str/starts-with? txt "::")
                                nw  (if dc?
                                      (str "::" (p/written-name new-name))
                                      (str ":" new-name))]]
                      (if (and dc? (not (p/reads-id? nw new-id)))
                        ::refuse
                        [(:uri blk) {:range lr :newText nw}])))
            ;; the edits of the targets for which `use?` holds, each judged in
            ;; `ws'`, the workspace as `done` leaves it
            judge  (fn [done use?]
                     (let [ws' (reindexed workspace done)]
                       (for [{:keys [index]} (all-docs workspace)
                             :let [index' (index-of ws' (:uri index))]
                             [r r'] (map vector (:refs index) (:refs index'))
                             :when (= use? (use-place? (:info index) (:place r)))
                             :let [t      (first (:targets r))
                                   tr     (first (:target-ranges r))
                                   tf     (:tag-filter r)
                                   ctx    (target-ctx index r tr)
                                   before (resolve-target index workspace t (:place r) tf)
                                   idxs   (set (keep-indexed
                                                (fn [i s] (when (and (= (name (:id blk)) (:name s))
                                                                     (same-block? blk (:block (segment-target index workspace r s))))
                                                            i))
                                                (:segments r)))
                                   parts  (str/split (name t) #"\." -1)
                                   keep   (if (seq idxs)
                                            (keyword (namespace t) (str/join "." (map-indexed #(if (idxs %1) new-name %2) parts)))
                                            t)
                                   after  (resolve-target index' ws' keep (:place r') (:tag-filter r'))
                               ;; no edit where the form there cannot write the target
                               edit   (fn [text kw]
                                        (if-let [text (put ctx text kw)]
                                          [(:uri index) {:range tr :newText text}]
                                          ::refuse))]]
                         (cond
                           (= (outcome before) (outcome after))
                           (when (seq idxs) (edit (renamed index tr (:segments r) idxs new-name) keep))
                           (= :ok (:status before))
                           (let [want  (:block before)
                                 last* (if (idxs (dec (count parts))) new-id (keyword (last parts)))
                                 ss    (shortest-spellings index' ws' want last* (:place r') (constantly true) (:tag-filter r'))]
                             (if (= 1 (count ss))
                               (edit (write-target ctx (first ss))
                                     (spelled-kw (first ss)))
                               ::refuse))
                           :else ::refuse))))
            ;; a `:use` target resolves as though no block used another, and
            ;; every other target depends on those only through the blocks they
            ;; resolve to: rewrite them first
            uses   (when-not (some #{::refuse} decl)
                     (remove nil? (judge decl true)))
            others (when (and (not (some #{::refuse} decl)) (not (some #{::refuse} uses)))
                     (remove nil? (judge (concat decl uses) false)))
            edits  (concat uses others)]
        (when (and (not (some #{::refuse} decl)) (not (some #{::refuse} edits)))
          (reduce (fn [m [uri e]] (update m uri (fnil conj []) e))
                  {} (concat decl edits)))))))
