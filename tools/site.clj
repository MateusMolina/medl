;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns site
  "Renders the website, medl.dev, into target/site/: the landing page from
  docs/index.medl, the contributing page from docs/contributing.medl, the
  specification's overview from docs/architecture.medl, and one page per
  spec/*.medl. Project tooling, not part of
  medl: it reads documents only through the medl command (MEDL_COMMAND, else
  `bb medl`), as any backend would, and gives the landing page's own blocks
  (:tagline, :principle, :usecase, :snippet, :step, :way, :editor, :tool, :cta,
  :pages, :components) their HTML. The live editor is the ClojureScript build of medl's own
  parser and analysis with tools/site/editor.cljs, compiled with the clojure
  command."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [hiccup2.core :as h]
            [site.highlight :as hl]
            [site.pretty :refer [pretty]]))

(def repo (str (fs/absolutize ".")))
(def out-dir "target/site")
(def github "https://github.com/MateusMolina/medl/blob/main/")

;; ---------------------------------------------------------------- the command

(defn- medl-cmd []
  (if-let [c (System/getenv "MEDL_COMMAND")]
    (str/split (str/trim c) #"\s+")
    ["bb" "--config" (str (fs/path repo "bb.edn")) "medl"]))

(defn- medl
  "Runs the medl command with args; returns {:out :err}, throwing on failure."
  [& args]
  (let [cmd (concat (medl-cmd) (map str args))
        r   (apply p/shell {:out :string :err :string :continue true} cmd)]
    (when-not (zero? (:exit r))
      (throw (ex-info (str "medl failed: " (str/join " " cmd) "\n" (:err r)) r)))
    (select-keys r [:out :err])))

(defn- read-edn [s] (edn/read-string {:default tagged-literal} s))

;; ------------------------------------------------------------------ the tree

(defn- block? [x] (and (vector? x) (keyword? (first x))))
(defn- tag [b] (first b))
(defn- kids [b] (rest b))
(defn- kid [b t] (some #(when (and (block? %) (= t (tag %))) %) (kids b)))
(defn- find-block
  "The first block of tag `t` in `x`, at any depth."
  [x t]
  (cond (and (block? x) (= t (tag x))) x
        (coll? x) (some #(find-block % t) x)))

(defn- first-id [b] (some-> (kid b :id) second))
(defn- head [b] (kid b :h))

(defn- id-chains
  "The id chain (outermost first) of every block of `doc` that has an id."
  [doc]
  (let [acc (volatile! [])]
    (letfn [(walk [x chain]
              (cond
                (block? x) (let [chain (if-let [k (first-id x)] (conj chain k) chain)]
                             (when (first-id x) (vswap! acc conj chain))
                             (run! #(walk % chain) (kids x)))
                (map? x)   (run! #(walk % chain) (concat (keys x) (vals x)))
                (coll? x)  (run! #(walk % chain) x)))]
      (walk doc [])
      @acc)))

(defn- anchors
  "A map from the id chain of each block of `doc` with an id to its anchor: its
  endpoint's ids joined with `.`, the shortest final run of its chain that ends
  the chain of no other block, or its whole chain."
  [doc]
  (let [chains (id-chains doc)
        ends?  (fn [c run] (and (>= (count c) (count run))
                                (= run (subvec c (- (count c) (count run))))))]
    (into {}
          (for [c chains]
            (let [others (remove #{c} chains)
                  run    (or (some (fn [n] (let [r (subvec c (- (count c) n))]
                                             (when-not (some #(ends? % r) others) r)))
                                   (range 1 (inc (count c))))
                             c)]
              [c (str/join "." (map name run))])))))

;; --------------------------------------------------------------- snippets

(def ^:private wide
  "The columns EDN output is laid out in on a wide screen."
  56)

(def ^:private narrow
  "The columns EDN output is laid out in on a phone (CSS shows one or the other)."
  38)

(defn- run-label [[_ cmd & args] files]
  (case cmd
    :parse   (str "medl parse " (:file (first files)))
    :analyze "medl analyze ."
    :rename  (str "medl rename . " (str/join " " args))))

(defn- run-snippet
  "Writes the snippet's medl fences to a fresh folder and runs each `[:run …]`
  of it there; returns the files and, for each run, its label and output."
  [snip]
  (let [files (vec (for [b (kids snip)
                         :when (and (block? b) (= :code-block (tag b))
                                    (= :medl (second (kid b :lang))))]
                     {:file (or (second (kid b :file)) "doc.medl")
                      :text (last b)}))
        runs  (or (seq (filter #(and (block? %) (= :run (tag %))) (kids snip)))
                  [[:run :parse]])
        dir   (str (fs/create-temp-dir {:prefix "medl-site-"}))]
    (try
      (doseq [{:keys [file text]} files]
        (some-> (fs/parent (fs/path dir file)) fs/create-dirs)
        (spit (str (fs/path dir file)) (str text "\n")))
      {:files files
       :runs
       (vec
        (for [[_ cmd & args :as run] runs]
          (let [{:keys [out err]}
                (case cmd
                  :parse   (medl "parse" (fs/path dir (:file (first files))))
                  :analyze (medl "analyze" dir)
                  :rename  (apply medl "rename" dir (filter (complement block?) args)))
                v     (read-edn out)
                shown (when (= :analyze cmd)
                        (or (seq (keep #(when (= :show (tag %)) (second %))
                                       (filter block? args)))
                            (sort (keys v))))
                body  (fn [w]
                        (case cmd
                          :analyze (str/join "\n" (for [f shown]
                                                    (str ";; " f ", :document\n"
                                                         (pretty (get-in v [f :document]) 0 w (= w narrow)))))
                          (pretty v 0 w (= w narrow))))
                err   (str/replace (str/trim err) dir ".")
                errs  (when (seq err)
                        (str (str/join "\n" (map #(str ";; stderr: " %) (str/split-lines err))) "\n"))]
            {:label  (run-label run files)
             :out    (str errs (body wide))
             :narrow (str errs (body narrow))})))}
      (finally (fs/delete-tree dir)))))

;; ------------------------------------------------------------------ to HTML

(declare render render-kids)

(defn- title-of [doc] (apply str (filter string? (some-> (head doc) kids))))

(def ^:private plurals [[#"(s|x|ch|sh)$" "$1es"] [#"([^aeiou])y$" "$1ies"] [#"$" "s"]])

(defn- plural [s]
  (let [[re rep] (first (filter #(re-find (first %) s) plurals))]
    (str/replace-first s re rep)))

(defn- ref-text
  "How a reference reads in prose: the last name of its target, words apart."
  [[_ target & marks]]
  (let [words (-> (name target) (str/split #"\.") last (str/replace "-" " "))]
    (if (some #(and (block? %) (= :pl (tag %))) marks) (plural words) words)))

(defn- ref-href [ctx [_ target & marks]]
  (when-let [[_ path & ks] (some #(when (and (block? %) (= :resolved (tag %))) %) marks)]
    (let [page (get (:pages ctx) path)
          frag (when (seq ks) (str "#" (str/join "." (map name ks))))]
      (if page
        (str ((:rel ctx) page) frag)
        (str github path)))))

(defn- data? [x] (not (or (string? x) (block? x))))

(defn- props
  "The children of a generic block that are data or blocks holding only data
  and strings, such as `[:status :accepted]`: shown beside its tag."
  [b]
  (filter #(or (data? %)
               (and (block? %) (= :ref (tag %)))
               (and (block? %) (not (#{:h :id :p :list :code-block :sec} (tag %)))
                    (every? (fn [y] (or (data? y) (string? y))) (kids %))
                    (some data? (kids %))))
          (kids b)))

(defn- table-shape?
  "A block whose rows are blocks of one tag, each with a head and cells that
  hold only a head, as the spec's :markers and :roles: shown as a table."
  [b]
  (let [rows (remove #(and (block? %) (#{:id :h} (tag %))) (kids b))]
    (and (seq rows) (every? block? rows)
         (= 1 (count (distinct (map tag rows))))
         (every? (fn [r] (and (head r)
                              (every? #(and (block? %) (= 1 (count (kids %))) (head %))
                                      (remove #(#{:h :id} (tag %)) (kids r)))))
                 rows))))

(defn- anchor-of [ctx b]
  (when-let [k (first-id b)]
    (get (:anchors ctx) (conj (:chain ctx) k))))

(defn- deeper [ctx b]
  (cond-> ctx (first-id b) (update :chain conj (first-id b))))

(defn- tag-label [t] [:span.tag (name t)])

(defn- generic [ctx b inline?]
  (let [a     (anchor-of ctx b)
        ctx'  (deeper ctx b)
        ps    (set (props b))
        body  (remove #(or (ps %) (and (block? %) (#{:h :id} (tag %)))) (kids b))
        prop  (fn [x] (cond
                        (and (block? x) (= :ref (tag x))) [:span.prop "→ " (render ctx' x true)]
                        (block? x)
                        [:span.prop (name (tag x)) " " (str/join " " (map #(if (string? %) % (pr-str %)) (kids x)))]
                        :else [:span.prop (pr-str x)]))
        top   (list (tag-label (tag b))
                    (when a [:a.anchor {:href (str "#" a)} (str "#" a)])
                    (map prop ps)
                    (when-let [hd (head b)] [:span.head (render-kids ctx' hd true)]))]
    (if inline?
      [:span.blk {:id a :class (str "blk-" (name (tag b)))} top " " (render-kids ctx' body true)]
      [:div.blk {:id a :class (str "blk-" (name (tag b)))}
       [:div.blk-top top]
       (when (seq body)
         (if (table-shape? b)
           (let [rows (filter #(and (block? %) (not (#{:id :h} (tag %)))) body)
                 cols (distinct (mapcat #(map tag (remove (fn [c] (#{:h :id} (tag c))) (kids %))) rows))]
             [:div.table-wrap [:table
              [:thead [:tr [:th (name (tag (first rows)))] (for [c cols] [:th (name c)])]]
              [:tbody (for [r rows]
                        [:tr {:id (anchor-of ctx' r)}
                         [:td (render-kids (deeper ctx' r) (head r) true)]
                         (for [c cols] [:td (when-let [hd (some-> (kid r c) head)]
                                         (render-kids (deeper ctx' r) hd true))])])]]])
           [:div.blk-body (render-kids ctx' body false)]))])))

(defn- runs-html
  "Hiccup for highlighted runs: each classed run a span of class hl-<class>."
  [runs]
  (for [[c t] runs] (if c [:span {:class (str "hl-" (name c))} t] t)))

(defn- tree
  "The paths, sorted, drawn as a folder tree."
  [paths]
  (letfn [(build [ps] (reduce (fn [m p] (assoc-in m (str/split p #"/") nil)) (sorted-map) ps))
          (draw [m prefix]
            (let [ks (keys m)]
              (apply str
                     (for [[i k] (map-indexed vector ks)
                           :let [last? (= i (dec (count ks))) sub (get m k)]]
                       (str prefix (if last? "└── " "├── ") k (when sub "/") "\n"
                            (when sub (draw sub (str prefix (if last? "    " "│   ")))))))))]
    (str ".\n" (str/trimr (draw (build paths) "")))))

(defn- plain
  "The text of `x` as it reads, without markup."
  [x]
  (cond (string? x) x
        (not (block? x)) ""
        :else (case (tag x)
                :ref  (let [w (remove #(and (block? %) (#{:pl :tag :resolved :report} (tag %))) (drop 2 x))]
                        (if (seq w) (apply str (map plain w)) (ref-text x)))
                (:id :resolved :report :comment) ""
                :code (last x)
                (apply str (map plain (kids x))))))

(defn- mermaid-text
  "`s` as the text of a Mermaid markdown label."
  [s]
  (-> s (str/replace "\"" "#quot;") (str/replace "`" "'")
      (str/replace "<" "#lt;") (str/replace ">" "#gt;")
      (str/replace #"[*_]" "") (str/replace #"\s+" " ") str/trim))

(defn- diagram
  "A Mermaid flowchart of a :component block: each :input flowing into it and
  each :output out of it, labelled by its head; a reference the port holds,
  its type, labels its arrow."
  [b]
  (let [ports (fn [t] (filter #(and (block? %) (= t (tag %))) (kids b)))
        label (fn [x] (str "\"`" (mermaid-text x) "`\""))
        typed (fn [p] (when-let [r (kid p :ref)] (str "|" (label (ref-text r)) "|")))
        named (fn [p] (or (some-> (head p) plain not-empty) (some-> (kid p :ref) ref-text) (name (tag p))))]
    (str/join "\n"
              (concat ["flowchart LR"
                       (str "  c[\"`**" (mermaid-text (plain (head b))) "**`\"]:::comp")]
                      (map-indexed (fn [i p] (str "  i" i "(" (label (named p)) ") -->" (typed p) " c"))
                                   (ports :input))
                      (map-indexed (fn [i p] (str "  c -->" (typed p) " o" i "(" (label (named p)) ")"))
                                   (ports :output))
                      ["  classDef comp stroke-width:2px"]))))

(defn- target-head
  "The text of the head of the block a reference resolves to, or else how the
  reference reads."
  [ctx [_ _ & marks :as ref]]
  (let [[_ path & ks] (some #(when (and (block? %) (= :resolved (tag %))) %) marks)
        named (fn [x k] (some #(when (and (block? %) (some #{[:id k]} (kids %))) %)
                              (tree-seq coll? seq x)))
        b     (when path (reduce named (get-in ctx [:docs path :document]) ks))]
    (or (some-> b head plain not-empty) (ref-text ref))))

(defn- flows-diagram
  "A Mermaid flowchart of a :components block: each `[:flow from to] label` an
  arrow. An end is a string, drawn rounded, or a reference to a component,
  drawn by the head of its block."
  [ctx b]
  (let [label (fn [x] (str "\"`" (mermaid-text x) "`\""))
        flows (for [f (kids b) :when (and (block? f) (= :flow (tag f)))
                    :let [[from to :as ends] (filter #(or (string? %) (and (block? %) (= :ref (tag %)))) (kids f))]]
                (if (= 2 (count ends))
                  [from to (some-> (head f) plain not-empty)]
                  (throw (ex-info (str "a :flow needs two ends: " (pr-str f)) {}))))
        nodes (distinct (mapcat #(take 2 %) flows))
        id    (into {} (map-indexed (fn [i n] [n (str "n" i)]) nodes))]
    (str/join "\n"
              (concat ["flowchart LR"]
                      (for [n nodes]
                        (if (string? n)
                          (str "  " (id n) "(" (label n) ")")
                          (str "  " (id n) "[" (label (target-head ctx n)) "]:::comp")))
                      (for [[from to l] flows]
                        (str "  " (id from) " -->" (when l (str "|" (label l) "|")) " " (id to)))
                      ["  classDef comp stroke-width:2px"]))))

(defn- code-lines
  "Hiccup for highlighted runs, one block per line, so that a line too long
  for the screen wraps under its own indentation (see .ln in the CSS)."
  [runs]
  (for [{:keys [indent runs]} (hl/lines runs)]
    [:span.ln {:style (str "--i:" indent)} (runs-html runs)]))

(defn- edn-code
  "A pre of EDN output at both widths."
  [{:keys [out narrow]}]
  [:pre.edn [:code.w-wide (code-lines (hl/edn out))] [:code.w-narrow (code-lines (hl/edn narrow))]])

(defn- snippet
  "A snippet's source beside its output. On a narrow screen the two are tabs,
  chosen by radio buttons that only CSS reads, except in the principle, which
  asks the reader to compare them."
  [ctx b]
  (let [{:keys [files runs]} (run-snippet b)
        tabs? (not (:compare? ctx))
        group (str "snippet-" (swap! (:snippets ctx) inc))
        tab   (fn [side label checked?]
                (let [id (str group "-" side)]
                  (list [:input {:type "radio" :name group :id id :class (str "tab-" side) :checked checked?}]
                        [:label {:for id} label])))
        command (fn [label] (str/join " " (take 2 (str/split label #" "))))]
    [:div.snippet {:class (when tabs? "tabbed")}
     (when tabs?
       [:div.tabs {:role "radiogroup" :aria-label "Show"}
        (tab "source" (if (next files) (str (count files) " files") (:file (first files))) true)
        (tab "output" (str "$ " (command (:label (first runs)))) false)])
     [:div.pane
      (when (some #(str/includes? (:file %) "/") files)
        (list [:div.label "the folder"] [:pre.tree [:code (code-lines [[nil (tree (map :file files))]])]]))
      (for [{:keys [file text]} files]
        (list [:div.label {:class (when-not (next files) "only")} file] [:pre.medl [:code (code-lines (hl/medl text))]]))]
     [:div.pane
      (for [{:keys [label] :as run} runs]
        (list [:div.label {:class (when-not (next runs) "only")} "$ " label] (edn-code run)))]]))

(defn- editor
  "The live editor, holding the text of the block's medl fence, and, until the
  script runs, what `medl parse` gives for it."
  [ctx b]
  (let [text (some #(when (and (block? %) (= :code-block (tag %))) (last %)) (kids b))
        {:keys [runs]} (run-snippet [:snippet [:code-block [:lang :medl] text]])]
    [:div.editor
     [:div.pane
      [:div.label "doc.medl"]
      [:div.editor-wrap
       [:pre.editor-hl {:aria-hidden "true"} [:code (runs-html (hl/medl text)) "\n"]]
       [:textarea {:spellcheck "false" :autocapitalize "off" :aria-label "medl text"} text]]]
     [:div.pane
      [:div.label "$ "
       [:select {:aria-label "command"}
        [:option {:value "parse"} "medl parse doc.medl"]
        [:option {:value "analyze"} "medl analyze ."]]]
      [:pre.editor-out [:code (code-lines (hl/edn (:narrow (first runs))))]]]]))

(defn- heading [ctx b level]
  (let [a (anchor-of ctx b)]
    [(keyword (str "h" (min 6 level))) {:id a}
     (render-kids (deeper ctx b) (head b) true)
     (when a [:a.anchor {:href (str "#" a)} "#"])]))

(defn render [ctx x inline?]
  (cond
    (string? x) x
    (not (block? x)) [:code.data (pr-str x)]
    :else
    (let [t (tag x) ctx' (deeper ctx x)]
      (case t
        (:id :path :resolved :report :comment :run :file :lang :menu :credit) nil
        :h       (render-kids ctx x true)
        :doc     (list (when (head x)
                         (if (= "medl" (title-of x))
                           [:h1.logo [:span.colon ":"] "medl"]
                           [:h1 (render-kids ctx (head x) true)]))
                       (render-kids ctx (remove #(and (block? %) (= :h (tag %))) (kids x)) false))
        :sec     [:section {:id (anchor-of ctx x)}
                  (heading ctx x (inc (:depth ctx 1)))
                  (render-kids (update ctx' :depth (fnil inc 1))
                               (remove #(and (block? %) (#{:h :id} (tag %))) (kids x)) false)]
        :p       [:p {:id (anchor-of ctx x)} (render-kids ctx' (kids x) true)]
        :list    (let [ordered? (kid x :ordered)
                       start    (some-> (kid x :start) second)]
                   [(if ordered? :ol :ul) (when start {:start start})
                    (render-kids ctx' (remove #(and (block? %) (#{:ordered :start} (tag %))) (kids x)) false)])
        :item    [:li {:id (anchor-of ctx x)} (render-kids ctx' (kids x) true)]
        :b       [:strong (render-kids ctx' (kids x) true)]
        :i       [:em (render-kids ctx' (kids x) true)]
        :s       [:del (render-kids ctx' (kids x) true)]
        :span    [:span {:id (anchor-of ctx x)} (render-kids ctx' (kids x) true)]
        :code    (if (= :math (second (kid x :lang)))
                   [:code.math (last x)]
                   [:code (last x)])
        :code-block (let [lang (second (kid x :lang))
                          text (first (filter string? (kids x)))]
                      [:pre {:id (anchor-of ctx x) :class (some-> lang name)}
                       [:code (case lang
                                :medl (code-lines (hl/medl text))
                                (:clj :clojure :edn) (code-lines (hl/edn text))
                                (code-lines [[nil text]]))]])
        :ref     (let [href  (ref-href ctx x)
                       words (remove #(and (block? %) (#{:pl :tag :resolved :report} (tag %))) (drop 2 x))]
                   [:a {:class (if href "ref" "ref unresolved") :href href
                        :title (str "@" (subs (str (second x)) 1))}
                    (if (seq words) (render-kids ctx' words true) (ref-text x))])
        :refs    (interpose ", " (map #(render ctx % true) (filter block? (kids x))))
        :error   [:span.error (last x)]
        ;; the landing page's own blocks
        :tagline [:p.tagline (render-kids ctx' (kids x) true)]
        :usecase [:section.usecase {:id (anchor-of ctx x)}
                  (heading ctx x 2)
                  (render-kids ctx' (remove #(and (block? %) (#{:h :id} (tag %))) (kids x)) false)]
        :snippet (snippet ctx x)
        :component (let [g (generic ctx (vec (remove #(and (block? %) (#{:input :output} (tag %))) x)) inline?)]
                     (if inline?
                       g
                       (let [[t attrs top & more] g]
                         (into [t attrs top [:figure.diagram [:pre.mermaid (diagram x)]]] more))))
        :components [:figure.diagram {:id (anchor-of ctx x)} [:pre.mermaid (flows-diagram ctx x)]]
        :principle [:section.principle {:id (anchor-of ctx x)}
                    [:div.kicker "The principle"]
                    (heading ctx x 2)
                    (render-kids (assoc ctx' :compare? true) (remove #(and (block? %) (#{:h :id} (tag %))) (kids x)) false)]
        :way     [:section.way {:id (anchor-of ctx x)}
                  (when-let [by (kid x :by)]
                    [:div.kicker (str/capitalize (name (second by)))])
                  (heading ctx x 3)
                  (render-kids ctx' (remove #(and (block? %) (#{:h :id :by} (tag %))) (kids x)) false)]
        :step    [:section.step {:id (anchor-of ctx x)}
                  (heading ctx x 3)
                  (render-kids ctx' (remove #(and (block? %) (#{:h :id} (tag %))) (kids x)) false)]
        :editor  (editor ctx x)
        :cta     [:p.cta (render-kids ctx' (kids x) true)]
        :tool    [:div.tool {:id (anchor-of ctx x)}
                  [:h3 (render-kids ctx' (head x) true)]
                  (render-kids ctx' (remove #(and (block? %) (#{:h :id} (tag %))) (kids x)) false)]
        :link    [:a {:href (second (kid x :href))}
                  (render-kids ctx' (remove #(and (block? %) (= :href (tag %))) (kids x)) true)]
        :pages   [:ul.pages
                  (for [{:keys [path title]} (:spec-pages ctx)]
                    [:li [:a {:href ((:rel ctx) (get (:pages ctx) path))} title]])]
        (generic ctx x inline?)))))

(defn render-kids [ctx xs inline?]
  (let [xs (if (block? xs) (kids xs) xs)]
    (doall (map #(render ctx % inline?) xs))))

;; ------------------------------------------------------------------- pages

(def css "
:root{--fg:#1d1d1f;--mute:#6b6b70;--line:#e4e4e8;--bg:#fff;--soft:#f6f6f8;--accent:#3b5bdb;
--h-tag:#7048e8;--h-id:#c2255c;--h-ref:#2b8a3e;--h-str:#0b7285;--h-data:#d9480f;--h-code:#9c36b5;--h-com:#868e96}
@media (prefers-color-scheme:dark){:root{--fg:#e8e8ea;--mute:#9a9aa2;--line:#2c2c31;--bg:#141416;--soft:#1c1c20;--accent:#8ea2ff;
--h-tag:#b197fc;--h-id:#f783ac;--h-ref:#8ce99a;--h-str:#66d9e8;--h-data:#ffa94d;--h-code:#e599f7;--h-com:#737880}}
*{box-sizing:border-box}
html{-webkit-text-size-adjust:100%;text-size-adjust:100%}
pre code{display:block}
.ln{display:block;white-space:pre-wrap;overflow-wrap:anywhere;padding-left:calc((var(--i) + 2) * 1ch);text-indent:calc((var(--i) + 2) * -1ch)}
.ln:empty::after{content:'\\200b'}
.w-narrow{display:none!important}
.table-wrap{overflow-x:auto;-webkit-overflow-scrolling:touch}
.table-wrap table{min-width:28rem}
body{margin:0;font:16px/1.6 system-ui,-apple-system,sans-serif;color:var(--fg);background:var(--bg)}
main{max-width:1080px;margin:0 auto;padding:1.5rem 1.25rem 4rem}
nav{max-width:1080px;margin:0 auto;padding:1rem 1.25rem;display:flex;gap:1rem;flex-wrap:wrap;font-size:.92rem;border-bottom:1px solid var(--line)}
nav a{color:var(--mute);text-decoration:none} nav a.home{color:var(--fg);font:700 1rem ui-monospace,SFMono-Regular,Menlo,monospace}
.colon{color:var(--accent)}
h1.logo{font:800 3.4rem/1.1 ui-monospace,SFMono-Regular,Menlo,monospace;letter-spacing:-.04em;margin:1.5rem 0 .5rem}
nav a.current{color:var(--fg)} nav .ref{border:0}
nav .menu{margin-left:auto;display:flex;gap:1rem;flex-wrap:wrap}
figure.diagram{margin:.5rem 0 .75rem;font-weight:400}
pre.mermaid{background:none;padding:0;margin:0;text-align:left}
pre.mermaid:not([data-processed]){visibility:hidden;height:6rem}
nav.sub{border-bottom:1px solid var(--line);padding-top:.6rem;padding-bottom:.6rem;font-size:.85rem}
footer p{margin:0 0 .3rem;color:var(--fg)}
@media (max-width:560px){
  .w-wide{display:none!important} .w-narrow{display:block!important}
  body{font-size:15.5px}
  main{padding:1rem .9rem 3rem}
  nav{padding:.7rem .9rem;gap:.4rem .9rem}
  nav .menu{margin-left:0;width:100%;gap:.35rem 1rem;font-size:.9rem}
  nav.sub{gap:.3rem .9rem;font-size:.85rem}
  h1{font-size:1.9rem} h1.logo{font-size:2.7rem;margin-top:.75rem}
  h2{font-size:1.3rem;margin-top:2.25rem} .principle h2{font-size:1.45rem}
  .tagline{font-size:1.08rem}
  .principle{padding:1rem .9rem;margin-top:1.75rem}
  .way{padding:.85rem .9rem}
  pre{padding:.65rem .7rem;border-radius:6px}
  code,pre{font-size:12.5px}
  .snippet,.editor{gap:.25rem}
  .blk{padding-left:.6rem}
  .step h3{font-size:1.1rem}
  .editor-wrap,.editor-out{height:20rem}
  footer{padding:1rem .9rem 2.5rem}
}
@media (max-width:760px), (pointer:coarse){
  .editor-wrap pre,.editor-wrap textarea{font-size:16px}
}
a{color:var(--accent)}
h1{font-size:2.6rem;margin:.5rem 0 .25rem;letter-spacing:-.02em}
h2{margin-top:2.75rem;font-size:1.45rem} h3{margin-bottom:.25rem}
.blk-top a.anchor{margin:0 .5rem 0 0}
a.anchor{margin-left:.4rem;color:var(--line);text-decoration:none;font-weight:400;font-size:.8em}
code,pre{font:13.5px/1.5 ui-monospace,SFMono-Regular,Menlo,monospace}
:not(pre)>code{background:var(--soft);padding:.05em .3em;border-radius:4px}
pre{background:var(--soft);padding:.8rem 1rem;border-radius:8px;overflow-x:auto;margin:.25rem 0 1rem}
.tagline{font-size:1.25rem;color:var(--mute);max-width:42rem}
.snippet{display:grid;grid-template-columns:minmax(0,1fr) minmax(0,1fr);gap:1rem;margin-top:1rem}
@media (max-width:760px){.snippet{grid-template-columns:1fr}}
.tabs{display:none}
@media (max-width:760px){
  .tabbed{gap:0!important}
  .tabs{display:flex;gap:1.1rem;border-bottom:1px solid var(--line);margin-bottom:.25rem}
  .tabs input{position:absolute;opacity:0;pointer-events:none}
  .tabs label{font:12.5px ui-monospace,monospace;color:var(--mute);padding:.6rem .1rem;border-bottom:2px solid transparent;margin-bottom:-1px;cursor:pointer}
  .tabs input:checked+label{color:var(--fg);border-bottom-color:var(--accent)}
  .tabs input:focus-visible+label{outline:2px solid var(--accent);outline-offset:2px;border-radius:4px}
  .tabbed .label.only{display:none}
  .tabbed:has(.tab-source:checked)>.pane:nth-of-type(3),.tabbed:has(.tab-output:checked)>.pane:nth-of-type(2){display:none}
}
.label{font:12px ui-monospace,monospace;color:var(--mute);margin-top:.5rem}
.tool{margin:1rem 0} .tool p{margin:.2rem 0;color:var(--mute)}
.cta a{display:inline-block;margin-top:.5rem;padding:.55rem 1.1rem;border-radius:8px;background:var(--accent);color:var(--bg);text-decoration:none;font-weight:600}
.principle{margin:2.5rem 0 1rem;padding:1.25rem 1.5rem;border:1px solid var(--line);border-radius:12px;background:var(--soft)}
.principle h2{margin:.1rem 0 .5rem;font-size:1.8rem}
.principle pre{background:var(--bg)}
.way{margin:1.25rem 0;padding:1rem 1.25rem;border:1px solid var(--line);border-radius:12px}
.way h3{margin:.35rem 0 .5rem}
.way .cta a{margin-top:.25rem}
.kicker{font:600 11px ui-monospace,monospace;text-transform:uppercase;letter-spacing:.08em;color:var(--accent)}
main{counter-reset:step}
.step h3::before{counter-increment:step;content:counter(step);display:inline-block;width:1.6rem;height:1.6rem;margin-right:.6rem;border-radius:50%;background:var(--accent);color:var(--bg);font-size:.9rem;line-height:1.6rem;text-align:center;vertical-align:.1em}
.step{margin-top:2rem}
.editor{display:grid;grid-template-columns:minmax(0,1fr) minmax(0,1fr);gap:1rem}
@media (max-width:760px){.editor{grid-template-columns:1fr}}
.editor-wrap{position:relative;height:26rem;margin:.25rem 0 1rem}
.editor-wrap pre,.editor-wrap textarea{position:absolute;inset:0;margin:0;padding:.8rem 1rem;border-radius:8px;font:13.5px/1.5 ui-monospace,SFMono-Regular,Menlo,monospace;letter-spacing:0;white-space:pre;tab-size:4;overflow:auto}
.editor-wrap pre{overflow:hidden;pointer-events:none;border:1px solid transparent;background:var(--soft)}
.editor-wrap textarea{z-index:1}
.editor-wrap textarea{background:transparent;color:transparent;caret-color:var(--fg);border:1px solid var(--line);resize:none;outline:none}
.editor-wrap textarea:focus{border-color:var(--accent)}
.editor:not(.live) .editor-hl{visibility:hidden} .editor:not(.live) textarea{color:var(--fg)}
.editor-out{height:26rem;overflow:auto;margin:.25rem 0 1rem}
.editor select{font:12px ui-monospace,monospace;color:var(--fg);background:var(--soft);border:1px solid var(--line);border-radius:4px;padding:.1rem .3rem}
.hl-marker,.hl-heading{color:var(--accent);font-weight:700}
.hl-strong{font-weight:700} .hl-emphasis{font-style:italic} .hl-strikethrough{text-decoration:line-through}
.hl-code,.hl-math{color:var(--h-code)} .hl-comment{color:var(--h-com);font-style:italic}
.hl-reference,.hl-link{color:var(--h-ref)} .hl-id{color:var(--h-id)} .hl-tag{color:var(--h-tag)}
.hl-string{color:var(--h-str)} .hl-data{color:var(--h-data)} .hl-escape{color:var(--h-com)}
.blk{border-left:3px solid var(--line);padding:.1rem 0 .1rem .9rem;margin:.9rem 0}
.blk-req{border-left-color:var(--accent)}
.blk-top{font-weight:600}
span.blk{border:0;padding:0;margin:0}
.tag{font:600 11px ui-monospace,monospace;text-transform:uppercase;letter-spacing:.04em;color:var(--mute);margin-right:.5rem}
.prop{font:12px ui-monospace,monospace;color:var(--mute);margin-right:.5rem}
.blk-body{font-weight:400}
.ref{text-decoration:none;border-bottom:1px dotted var(--accent)}
.ref.unresolved{color:#c92a2a;border-bottom-color:#c92a2a}
.error{color:#c92a2a}
table{border-collapse:collapse;margin:.5rem 0 1rem;font-size:.95rem}
th,td{border:1px solid var(--line);padding:.35rem .6rem;text-align:left;vertical-align:top}
th{font:600 11px ui-monospace,monospace;text-transform:uppercase;color:var(--mute)}
ul.pages{columns:2}
footer{max-width:1080px;margin:0 auto;padding:1rem 1.25rem 3rem;color:var(--mute);font-size:.85rem}
")

(def ^:private mermaid-init
  "Draws the page's component diagrams with Mermaid, in the site's colours."
  "import mermaid from 'https://cdn.jsdelivr.net/npm/mermaid@11.4.1/dist/mermaid.esm.min.mjs';
if (innerWidth < 700) for (const d of document.querySelectorAll('pre.mermaid'))
  d.textContent = d.textContent.replace(/^flowchart LR/, 'flowchart TD');
const dark = matchMedia('(prefers-color-scheme: dark)').matches;
mermaid.initialize({startOnLoad: true, securityLevel: 'strict', theme: 'base',
  flowchart: {curve: 'basis', wrappingWidth: 220, padding: 12},
  themeVariables: dark
    ? {fontFamily: 'system-ui, sans-serif', fontSize: '14px', primaryColor: '#1c1c20', primaryBorderColor: '#8ea2ff',
       primaryTextColor: '#e8e8ea', lineColor: '#9a9aa2', edgeLabelBackground: '#141416', tertiaryColor: '#141416'}
    : {fontFamily: 'system-ui, sans-serif', fontSize: '14px', primaryColor: '#f6f6f8', primaryBorderColor: '#3b5bdb',
       primaryTextColor: '#1d1d1f', lineColor: '#6b6b70', edgeLabelBackground: '#ffffff', tertiaryColor: '#ffffff'}});")

(defn- editor-loader
  "Loads the live editor's script from `src` once an editor is near the screen;
  until then the page shows the output rendered with it."
  [src]
  (str "const near = new IntersectionObserver(es => {
  if (!es.some(e => e.isIntersecting)) return;
  near.disconnect();
  document.head.append(Object.assign(document.createElement('script'), {src: '" src "'}));
}, {rootMargin: '800px'});
for (const e of document.querySelectorAll('.editor')) near.observe(e);"))

(defn- page-html [ctx title nav-items body]
  (str "<!DOCTYPE html>\n"
       (h/html
        [:html {:lang "en"}
         [:head
          [:meta {:charset "utf-8"}]
          [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
          [:title title]
          [:link {:rel "stylesheet" :href ((:rel ctx) "style.css")}]]
         [:body
          [:nav
           [:a.home {:href ((:rel ctx) "index.html")} [:span.colon ":"] "medl"]
           [:span.menu
            (for [r (filter block? (some-> (:menu ctx) kids))] (render ctx r true))
            [:a {:href "https://github.com/MateusMolina/medl"} "GitHub"]]]
          (when (seq nav-items)
            [:nav.sub
             (for [{:keys [href label current?]} nav-items]
               [:a {:href href :class (when current? "current")} label])])
          [:main body]
          (when (:editor? ctx) [:script (h/raw (editor-loader ((:rel ctx) "editor.js")))])
          (when (:diagrams? ctx) [:script {:type "module"} (h/raw mermaid-init)])
          [:footer (when-let [c (:credit ctx)] [:p (render-kids ctx c true)])
           "Rendered from " [:a {:href (str github (:source ctx))} (:source ctx)]
           " by tools/site.clj."]]])))

(defn- rel-fn
  "Relative hrefs from the page at `from`, both paths relative to the site root."
  [from]
  (let [dir (or (fs/parent (fs/path from)) (fs/path ""))]
    (fn [to] (str/replace (str (fs/relativize dir (fs/path to))) "\\" "/"))))


(defn- check-links
  "Warns of each link to a page of the site whose fragment names no element."
  [rendered]
  (let [ids (into {} (for [[page html] rendered]
                       [page (set (map second (re-seq #"id=\"([^\"]+)\"" html)))]))]
    (doseq [[page html] rendered
            [_ file frag] (re-seq #"href=\"([^\"#:]*)#([^\"]+)\"" html)
            :let [target (if (str/blank? file)
                           page
                           (str (fs/normalize (fs/path (or (fs/parent (fs/path page)) "") file))))]
            :when (and (contains? ids target) (not ((ids target) frag)))]
      (binding [*out* *err*]
        (println (str "site: " page ": no #" frag " in " target))))))

(defn- build-editor!
  "Compiles the live editor to target/site/editor.js with the clojure command,
  when its sources changed since the last build (target/site-build/)."
  []
  (let [js   "target/site-build/editor.js"
        srcs (concat (fs/glob repo "src/medl/*.cljc") (fs/glob repo "tools/site/*.clj{c,s}"))]
    (if-not (fs/which "clojure")
      (binding [*out* *err*]
        (println "site: no clojure command; the editor shows its first output and does not run"))
      (do
        (when (or (not (fs/exists? js)) (seq (fs/modified-since js srcs)))
          (println "site: compiling the live editor (ClojureScript, advanced optimizations)")
          (p/shell "clojure" "-Sdeps" "{:aliases {:site {:extra-paths [\"tools\"]}}}" "-M:cljs:site"
                   "-m" "cljs.main" "-co" "{:closure-warnings {:non-standard-jsdoc :off}}" "-O" "advanced" "-d" "target/site-build/out"
                   "-o" js "-c" "site.editor"))
        (fs/copy js (fs/path out-dir "editor.js") {:replace-existing true})))))

(def ^:private doc-pages
  "The pages rendered from docs/, besides the spec's: source to page."
  {"docs/index.medl"        "index.html"
   "docs/architecture.medl" "architecture.html"
   "docs/contributing.medl" "contributing.html"})

(defn -main [& _]
  (let [sources (concat (keys doc-pages)
                        (sort (map #(str (fs/relativize repo %)) (fs/glob repo "spec/*.medl"))))
        ws      (str (fs/create-temp-dir {:prefix "medl-site-ws-"}))
        _       (doseq [f (concat sources ["workflow/workflow.medl"])]
                  (fs/create-dirs (fs/parent (fs/path ws f)))
                  (fs/copy (fs/path repo f) (fs/path ws f)))
        {:keys [out err]} (medl "analyze" ws)
        _       (fs/delete-tree ws)
        _       (when (seq (str/trim err))
                  (binding [*out* *err*] (println (str/trim (str/replace err ws "")))))
        docs    (read-edn out)
        pages   (into doc-pages
                      (for [s sources :when (str/starts-with? s "spec/")]
                        [s (str "spec/" (fs/strip-ext (fs/file-name s)) ".html")]))
        spec-pages (for [s sources :when (str/starts-with? s "spec/")]
                     {:path s :title (str/replace (title-of (get-in docs [s :document]))
                                                  #"^medl — " "")})
        landing (get-in docs ["docs/index.medl" :document])
        rendered
        (into {}
              (for [s sources]
                (let [page (pages s)
                      doc  (get-in docs [s :document])
                      ctx  {:docs docs :pages pages :spec-pages spec-pages :rel (rel-fn page)
                            :editor? (str/includes? (pr-str doc) "[:editor")
                            :diagrams? (boolean (or (find-block doc :component) (find-block doc :components)))
                            :menu    (find-block landing :menu)
                            :credit  (find-block landing :credit)
                            :anchors (anchors doc) :chain [] :depth 1 :source s
                            :snippets (atom 0)}
                      nav  (when (or (= s "docs/architecture.medl") (str/starts-with? s "spec/"))
                             (for [{:keys [path title]} (cons {:path "docs/architecture.medl" :title "overview"}
                                                              spec-pages)]
                               {:href ((:rel ctx) (pages path)) :label title
                                :current? (= path s)}))]
                  [page (page-html ctx (if (= s "docs/index.medl") "medl" (title-of doc))
                                   nav (render ctx doc false))])))]
    (fs/create-dirs (fs/path out-dir "spec"))
    (spit (str (fs/path out-dir "style.css")) css)
    (doseq [[page html] rendered]
      (spit (str (fs/path out-dir page)) html))
    (build-editor!)
    (check-links rendered)
    (println (str "site: wrote " (count rendered) " pages to " out-dir "/"))))
