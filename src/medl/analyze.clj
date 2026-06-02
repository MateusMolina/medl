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

(defn- seg->kw [s]
  (if (str/includes? s "/")
    (let [segs (str/split s #"/")]
      (keyword (last (butlast segs)) (last segs)))
    (keyword s)))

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

(defn- scan [src]
  (let [lines (vec (str/split-lines src))]
    (loop [i 0, fence false, refs [], defs [], headings []]
      (if (>= i (count lines))
        {:lines lines :refs refs :defs defs :headings headings}
        (let [l     (nth lines i)
              tl    (str/triml l)
              fopen (str/starts-with? tl "```")]
          (cond
            fence (recur (inc i) (not fopen) refs defs headings)
            fopen (recur (inc i) true refs defs headings)
            :else
            (let [hm  (re-matches heading-re l)
                  ml  (mask-inline-code l)
                  rng (fn [s e] {:start {:line i :character s} :end {:line i :character e}})]
              (recur (inc i)
                     false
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
    {:uri uri :basename (basename uri) :lines lines :refs refs :headings headings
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

(defn- resolve-target
  "Resolve a target keyword against this index + workspace (basename->{:uri :index}).
  Returns {:status :ok :locations [..]} | {:status :error} | {:status :missing-doc}."
  [idx workspace target]
  (if-let [ns* (namespace target)]
    (if-let [doc (get workspace ns*)]
      (let [rs (get (:def-ranges (:index doc)) (keyword (name target)))]
        (if (seq rs)
          {:status :ok :locations (mapv #(location (:uri doc) %) rs)}
          {:status :error}))
      {:status :missing-doc})
    (let [rs (get (:def-ranges idx) target)]
      (cond
        (seq rs) {:status :ok :locations (mapv #(location (:uri idx) %) rs)}
        (get workspace (name target))
        {:status :ok :locations [(location (:uri (get workspace (name target)))
                                           {:start {:line 0 :character 0} :end {:line 0 :character 0}})]}
        :else {:status :error}))))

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
    (->> (vals workspace)
         (mapcat (fn [{:keys [uri index]}]
                   (for [r (:refs index)
                         t (:targets r)
                         :when (and (= (keyword (name t)) id)
                                    (= (or (namespace t) (:basename index)) basename))]
                     (location uri (:range r)))))
         vec)))

(defn- describe [idx workspace target]
  (if-let [ns* (namespace target)]
    (if-let [doc (get workspace ns*)]
      (if-let [info (get (:tree-info (:index doc)) (keyword (name target)))]
        (str "**" (or (:label info) (name target)) "** — `" (:tag info) "` `" target "`")
        (str "`" target "` — _unresolved in " ns* "_"))
      (str "`" target "` — _document " ns* " not open_"))
    (if-let [info (get (:tree-info idx) target)]
      (str "**" (or (:label info) (name target)) "** — `" (:tag info) "` `" target "`")
      (if-let [doc (get workspace (name target))]
        (str "**" (or (:doc-title (:index doc)) (name target)) "** — document `" target "`")
        (str "`" target "` — _unresolved_")))))

(defn hover [idx workspace pos]
  (when-let [r (ref-at idx pos)]
    {:contents {:kind "markdown"
                :value (str/join "\n\n" (map #(describe idx workspace %) (:targets r)))}}))

(defn- forest [items min-level]
  (loop [items items, acc []]
    (if (or (empty? items) (< (:level (first items)) min-level))
      [acc items]
      (let [{:keys [level sym]} (first items)
            [children rest*] (forest (rest items) (inc level))]
        (recur rest* (conj acc (assoc sym :children (vec children))))))))

(defn document-symbols [idx]
  (let [lr (fn [ln] (let [t (nth (:lines idx) ln "")]
                      {:start {:line ln :character 0}
                       :end   {:line ln :character (max 1 (count t))}}))
        items (map (fn [h] {:level (:level h)
                            :sym {:name (:title h) :kind 3
                                  :range (lr (:line h)) :selectionRange (lr (:line h))}})
                   (:headings idx))]
    (first (forest items 1))))

(def ^:private tags
  ["b" "i" "s" "code" "link" "ref" "eval" "p" "ul" "ol" "li"
   "table" "thead" "tbody" "tr" "th" "td" "caption" "quote" "cite"
   "figure" "code-block" "sec"])

(defn completion [idx workspace pos]
  (let [line   (nth (:lines idx) (:line pos) "")
        before (subs line 0 (min (count line) (:character pos)))
        lb     (str/last-index-of before "[[")]
    (if (and lb (not (str/index-of (subs before lb) "]]")))
      (vec (concat
             (map (fn [id] {:label (name id) :kind 18 :detail "id (this document)"})
                  (keys (:def-ranges idx)))
             (for [{:keys [index]} (vals workspace)
                   :when (not= (:basename index) (:basename idx))
                   id (keys (:def-ranges index))]
               {:label (str (:basename index) "/" (name id)) :kind 18 :detail "id (other document)"})))
      (mapv (fn [t] {:label t :kind 14 :detail "block tag"}) tags))))

(defn diagnostics [idx workspace]
  (let [dups (->> (:def-ranges idx)
                  (filter (fn [[_ rs]] (> (count rs) 1)))
                  (mapcat (fn [[id rs]]
                            (map (fn [r] {:range r :severity 1 :source "medl"
                                          :message (str "duplicate :id " id)}) rs))))
        unresolved (for [r (:refs idx), t (:targets r)
                         :let [{:keys [status]} (resolve-target idx workspace t)]
                         :when (not= :ok status)]
                     {:range (:range r) :source "medl"
                      :severity (if (= :missing-doc status) 2 1)
                      :message (if (= :missing-doc status)
                                 (str "referenced document not open: " t)
                                 (str "unresolved reference: " t))})]
    (vec (concat dups unresolved))))

(defn- target->src [t] (if (namespace t) (str (namespace t) "/" (name t)) (name t)))

(defn- rebuild-ref [r id new-name base-of target-base]
  (let [body (->> (:targets r)
                  (map (fn [t]
                         (let [tb (or (namespace t) base-of)]
                           (if (and (= (keyword (name t)) id) (= tb target-base))
                             (if (namespace t) (str (namespace t) "/" new-name) new-name)
                             (target->src t)))))
                  (str/join " "))
        disp (when-let [d (:display r)] (str "|" (if (keyword? d) d d)))]
    (str "[[" body disp "]]")))

(defn rename
  "WorkspaceEdit changes-map {uri [{:range :newText}]} renaming the symbol at pos."
  [idx workspace pos new-name]
  (when-let [{:keys [basename id]} (cursor-symbol idx pos)]
    (->> (vals workspace)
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
