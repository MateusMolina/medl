;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.render
  "A small, dependency-light HTML renderer for a compiled medl tree.

  The input is the pure-EDN document tree (@tree) — the shape medl.parser
  emits, or one written by hand — so rendering is just a fold over data. A `.medl`
  source is accepted too and parsed first (see `-main`).

  `:eval` blocks are run first through medl.eval so replace-mode evals become
  their value and cell evals gain their `[:result {:for id} …]` sibling
  (@render/splice); pass
  `{:eval? false}` to render the source tree verbatim. References resolve to
  in-document anchors from a single pre-pass that maps every `:id` to its label."
  (:require [clojure.string :as str]
            [clojure.edn :as edn]
            [clojure.walk :as walk]
            [medl.eval :as ev]
            [medl.handlers :as h]
            [medl.query :as q]
            [medl.transform :as t]))

;; ---------------------------------------------------------------------------
;; escaping + small helpers
;; ---------------------------------------------------------------------------

(defn- esc [s]
  (-> (str s)
      (str/replace "&" "&amp;")
      (str/replace "<" "&lt;")
      (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;")))

(defn- attrs-of [x] (when (map? (second x)) (second x)))
(defn- kids-of  [x] (if (map? (second x)) (drop 2 x) (rest x)))

(defn- comment? [x] (and (vector? x) (= :comment (first x))))

(defn content
  "A block's content, the contract every backend needs (@render/backends): its
  children, its head among them — a head is ordinary content (@tree/head), so
  `[:cite {#x}] A. Censi, …` renders its text wherever the block puts it."
  [node]
  (kids-of node))

(defn- head? [x] (= :h (q/tag x)))

(defn- body-of
  "A block's children without its head, for a block that shows its head apart
  (a section's heading, a definition's term, an environment's title)."
  [node]
  (remove head? (kids-of node)))

(defn- id-attr [attrs]
  (if-let [id (:id attrs)] (str " id=\"" (name id) "\"") ""))

(defn- lang-class [attrs]
  (if-let [l (:lang attrs)]
    (if (= l :math) "" (str " class=\"lang-" (name l) "\""))
    ""))

(defn- text-of
  "Flatten the string content of a node's children, for figure/table labels."
  [nodes]
  (-> (->> nodes (filter string?) (apply str)) str/trim not-empty))

(defn- num-str
  "A stamped `:num` (@render/mode-stamp), a vector of integers, as this backend
  shows it: `[2 1 3]` → \"2.1.3\"."
  [num]
  (when (seq num) (str/join "." num)))

;; ---------------------------------------------------------------------------
;; reference labels — one pre-pass over the tree
;; ---------------------------------------------------------------------------

(defn collect-labels
  "Map every `:id` in the tree to {:tag .. :label ..}. The label is the section
  title, the figure/table caption text, or the id name as a last resort — the
  same rule the language server uses for hover."
  [tree]
  (let [acc (atom {})]
    (walk/postwalk
      (fn [x]
        (when (and (vector? x) (keyword? (first x))
                   (map? (second x)) (:id (second x)))
          (let [tag   (first x)
                attrs (second x)
                label (cond
                        ;; the head is the natural name (@tree/head) — a ref to
                        ;; a headed theorem/section reads its name even when
                        ;; the render-mode pass also stamped :num
                        (q/head-text x) (q/head-text x)
                        (string? (:title attrs)) (:title attrs)
                        ;; the render-mode pass stamped :num and :label — a ref
                        ;; to it reads "Theorem 3" / "Eq. 1.2"
                        (:num attrs) (str (some-> (:label attrs) (str " ")) (num-str (:num attrs)))
                        (= tag :figure) (text-of (drop 2 x))
                        (= tag :table)  (some #(when (and (vector? %) (= :caption (first %)))
                                                 (text-of (rest %)))
                                              (drop 2 x))
                        :else nil)]
            (swap! acc assoc (:id attrs)
                   {:tag tag :label (or label (name (:id attrs))) :attrs attrs})))
        x)
      tree)
    @acc))

;; ---------------------------------------------------------------------------
;; the fold
;; ---------------------------------------------------------------------------

(declare emit)

(defn- emit-seq [ctx level nodes]
  (apply str (map #(emit ctx level %) nodes)))

(defn anchor-resolver
  "The default, single-file ref resolver: `(fn [target] -> {:href :label} | nil)`.
  An in-document id resolves to a `#anchor`; anything else (a cross-document ref,
  since one file is rendered) is left unresolved. A downstream backend that sees
  the whole workspace (e.g. a book) supplies its own resolver in `ctx`, so
  cross-document refs become links to another page — the one extension point that
  turns the single-page renderer into a multi-page one."
  [labels]
  (fn [t] (when-let [info (get labels t)]
            {:href (str "#" (name t)) :label (:label info)})))

(defn- pluralize
  "Naive English plural — the `:plural`-default rule from render.medl (\"just add
  s\"). A target overrides it with an explicit `:plural`/`:plural-short`/… attr."
  [s] (when s (str s "s")))

(defn- concept-label
  "The label for a ref with no `:display`, per @render/ref-display. `base` is the
  default label collect-labels already resolved (section title, caption, number,
  or id). With a `:short`, the first mention shows the full form (`:full`, or
  `\"base (short)\"`) and later mentions show `:short`; otherwise the label is
  `base`."
  [attrs base first?]
  (let [short (:short attrs)]
    (cond
      (nil? short) base
      first?       (or (:full attrs) (str base " (" short ")"))
      :else        short)))

(defn- display-label
  "A keyword or vector `:display` hint resolved against the target's `attrs`:
  a form selector (`:title`/`:short`/`:full`/`:plural`/`:plural-short`/
  `:plural-full`, `:pl` for the plural), `:num`, or any attribute name; a vector
  shows several, in order. Returns nil for an unrecognised hint with no
  matching attr, so the caller can fall back to the default label."
  [attrs base d]
  (let [one (fn [k]
              (case k
                :title        base
                :short        (:short attrs)
                :full         (:full attrs)
                (:plural :pl) (or (:plural attrs) (pluralize base))
                :plural-short (or (:plural-short attrs) (pluralize (:short attrs)))
                :plural-full  (or (:plural-full attrs) (pluralize (:full attrs)))
                :num          (num-str (:num attrs))
                (some-> (get attrs k) str)))]
    (if (vector? d)
      (not-empty (->> d (map one) (remove str/blank?) (str/join " ")))
      (one d))))

(defn- emit-ref
  "Render a `[:ref …]` to its `targets`, its keyword children (@tree/ref-shape),
  resolving each through `ctx`'s `:resolve-ref`. The label follows
  @render/ref-display: a string `:display` is a literal alias; a keyword/vector
  `:display` selects the target's attributes; with none, the default first-vs-
  remaining rule applies, tracked in `ctx`'s `:seen` set. A ref to a numbered
  `:footnote` (@render/footnotes) renders as a superscript marker instead —
  unless a `:display` overrides. A target the resolver returns nil for is shown
  as plain, marked-unresolved text."
  [ctx attrs targets]
  (let [resolve* (:resolve-ref ctx)
        labels   (:labels ctx)
        seen     (:seen ctx)
        display  (:display attrs)]
    (->> targets
         (map (fn [t]
                (let [r      (resolve* t)
                      info   (get labels t)
                      tattrs (:attrs info)
                      base   (or (:label info) (:label r) (name t))
                      first? (if seen (not (contains? @seen t)) true)
                      _      (some-> seen (swap! conj t))
                      label  (or (cond
                                   (string? display)    display
                                   (and display tattrs) (display-label tattrs base display))
                                 (when tattrs (concept-label tattrs base first?))
                                 base)]
                  (cond
                    ;; a numbered footnote target: a superscript marker
                    (and r (nil? display) (:num tattrs) (= :footnote (:tag info)))
                    (str "<sup class=\"footnote-ref\"><a href=\"" (esc (:href r)) "\">"
                         (esc (num-str (:num tattrs))) "</a></sup>")

                    r
                    (str "<a class=\"ref\" href=\"" (esc (:href r)) "\">" (esc label) "</a>")

                    :else
                    (str "<span class=\"ref unresolved\" title=\"unresolved: " (esc t) "\">"
                         (esc label) "</span>")))))
         (str/join ", "))))

(defn- emit-quote [ctx level kids]
  (let [cite? #(and (vector? %) (= :cite (first %)))
        cites (filter cite? kids)
        body  (remove cite? kids)
        block? (some #(and (vector? %) (#{:p :list :table :figure :code-block :quote} (first %))) body)
        inner (if block? (emit-seq ctx level body)
                  (str "<p>" (emit-seq ctx level body) "</p>"))]
    (str inner (emit-seq ctx level cites))))

;; Block rendering is an OPEN multimethod on the block tag, so a backend or a
;; downstream user can teach the renderer a new block — `:req`, `:theorem`, `:act`
;; — with `(defmethod render-block :req …)`, without forking this namespace. The
;; arms below are the built-in defaults; the `:default` arm renders an unknown
;; tag as a generic labeled *environment* (see render-env), so a `:thm` or
;; `:proof` is presentable with zero registration.
(defmulti render-block
  "Render one `[tag attrs? & children]` block to HTML. Dispatches on the tag."
  (fn [_ctx _level node] (first node)))

(defn emit
  "Render one node (string, number, or `[tag attrs? & children]`) to HTML.
  `level` is the heading depth used when a `:sec` is opened."
  [ctx level node]
  (cond
    (string? node) (esc node)
    (number? node) (str node)
    (nil? node)    ""
    (vector? node) (render-block ctx level node)
    :else          (esc node)))

(defn render-env
  "The default rendering for a custom block — an *environment* in the LaTeX
  sense (theorem, proposition, example, proof, …): a `<div class=\"env
  env-<tag>\">` opening with a head line built from the block's kind label, its
  `:num` (as stamped by the render-mode pass), and its head (@tree/head), followed by
  the body. The kind label is the stamped `:label`, else the tag's
  entry in ctx's `:env-labels` map (a backend's mode configuration), else the
  capitalized tag name. Public so a backend arm can delegate to it after
  specializing only what it needs."
  [ctx level node]
  (let [tag   (first node)
        attrs (attrs-of node)
        kids  (body-of node)
        title (some->> (q/head node) kids-of (emit-seq ctx level))
        kind  (or (:label attrs)
                  (get (:env-labels ctx) tag)
                  (str/capitalize (name tag)))
        head  (str "<span class=\"env-kind\">" (esc kind)
                   (when (:num attrs) (str " " (esc (num-str (:num attrs))))) "</span>"
                   (when (seq title)
                     (str " <span class=\"env-title\">(" title ")</span>"))
                   ".")]
    (str "<div class=\"env env-" (name tag) "\"" (id-attr attrs) ">"
         "<p class=\"env-head\">" head "</p>"
         (emit-seq ctx level kids)
         "</div>")))

(defmethod render-block :default [ctx level node]
  ;; an unknown tag with content (its head included) is an environment — see
  ;; render-env; an attribute-only block (e.g. a :from/:to edge) renders nothing,
  ;; keeping the old wrapper-dropping fallback for invisible metadata blocks
  (if (seq (kids-of node))
    (render-env ctx level node)
    ""))

(defmacro ^:private defblock
  "Define a `render-block` arm with the usual `node`/`attrs`/`kids`/`id`/`labels`
  bindings in scope, cutting the boilerplate every simple block repeats."
  [tag [ctx level] & body]
  `(defmethod render-block ~tag [~ctx ~level node#]
     (let [~'node   node#
           ~'attrs  (attrs-of node#)
           ~'kids   (kids-of node#)
           ~'id     (id-attr ~'attrs)
           ~'labels (:labels ~ctx)]
       ~@body)))

(defblock :doc [ctx level] (emit-seq ctx level (body-of node)))
;; a head that its block does not show apart renders as its text, in place
;; (@tree/head): a cell's text, a citation's, a figure's caption
(defblock :h [ctx level] (emit-seq ctx level kids))
(defblock :sec [ctx level]
  ;; the render-mode pass stamps :num (hierarchical [2 1 3] → "2.1.3"); a section
  ;; it leaves unnumbered is numbered by the stylesheet
  (let [h (min 6 level)]
    (str "<section" id "><h" h ">"
         (when (:num attrs) (str "<span class=\"secnum\">" (esc (num-str (:num attrs))) "</span> "))
         (some->> (q/head node) kids-of (emit-seq ctx level)) "</h" h ">"
         (emit-seq ctx (inc level) (body-of node)) "</section>")))
;; Inline nodes stay inside a paragraph's <p>; anything else is a block child,
;; which HTML forbids inside <p> (@disc010/nesting-rule allows it in the tree).
(def ^:private inline-tags #{:b :i :s :code :link :ref :eval :comment :h})

(defn- inline-node? [x] (or (string? x) (not (vector? x)) (inline-tags (first x))))

(defblock :p [ctx level]
  ;; a paragraph with block children splits around them (@render/html):
  ;; [:p "x" [:list …] "y"] → <p>x</p><ul>…</ul><p class="cont">y</p>; a :p child
  ;; is a sub-paragraph, indented
  (let [runs (partition-by inline-node? (content node))]
    (apply str
           (map-indexed
             (fn [k run]
               (if (inline-node? (first run))
                 (str "<p" (if (zero? k) id " class=\"cont\"") ">" (emit-seq ctx level run) "</p>")
                 (apply str (for [b run]
                              (if (= :p (first b))
                                (str "<div class=\"p sub\">" (emit ctx level b) "</div>")
                                (emit ctx level b))))))
             runs))))
(defblock :b  [ctx level] (str "<strong" id ">" (emit-seq ctx level (content node)) "</strong>"))
(defblock :i  [ctx level] (str "<em" id ">" (emit-seq ctx level (content node)) "</em>"))
(defblock :s  [ctx level] (str "<s" id ">" (emit-seq ctx level (content node)) "</s>"))
;; a list (@parser/joins): ordered from its :start; an item with a :status is a
;; task (@parser/task-item)
(defblock :list [ctx level]
  (if (:ordered attrs)
    (str "<ol" id (when-let [s (:start attrs)] (str " start=\"" (esc s) "\"")) ">"
         (emit-seq ctx level kids) "</ol>")
    (str "<ul" id ">" (emit-seq ctx level kids) "</ul>")))
(defblock :item [ctx level]
  (if-let [st (:status attrs)]
    (str "<li class=\"task\"" id "><input type=\"checkbox\" disabled"
         (when (= :closed st) " checked") "> "
         (emit-seq ctx level (content node)) "</li>")
    (str "<li" id ">" (emit-seq ctx level (content node)) "</li>")))
(defblock :quote [ctx level] (str "<blockquote" id ">" (emit-quote ctx level kids) "</blockquote>"))
(defblock :cite  [ctx level] (str "<cite" id ">" (emit-seq ctx level (content node)) "</cite>"))
(defblock :link  [ctx level]
  (str "<a" id " href=\"" (esc (:href attrs)) "\" rel=\"noopener\">"
       (emit-seq ctx level kids) "</a>"))
(defblock :ref [ctx _] (emit-ref ctx attrs (filter keyword? kids)))
;; a block the parser could not read (@disc010/iss-attr-recovery): shown as its
;; source, flagged, so the rest of the page still renders
;; a `;;` note (@disc010/iss-trailing-comment): dropped by default; a draft or
;; review render passes `:show-comments` to see them in place
(defblock :comment [ctx _]
  (if (:show-comments ctx)
    (str "<span class=\"medl-comment\">" (esc (apply str kids)) "</span>")
    ""))
(defblock :error [_ _]
  (str "<pre class=\"medl-error\" title=\"" (esc (:message attrs)) "\">"
       (esc (apply str kids)) "</pre>"))
;; a `:def` is an ordinary block; this backend shows it as a paragraph-style
;; definition: its head (@tree/head) as a <dfn>, then the body. An id-bearing block like any other, so a
;; `@…` links to it and reads its label by the ref-display rules.
(defblock :def [ctx level]
  (str "<div class=\"def\"" id ">"
       ;; a numbered definition leads with its kind + number, environment-style
       (when (:num attrs)
         (str "<span class=\"env-kind\">" (esc (or (:label attrs) "Definition"))
              " " (esc (num-str (:num attrs))) "</span> "))
       "<dfn>" (some->> (q/head node) kids-of (emit-seq ctx level)) "</dfn> "
       (emit-seq ctx level (body-of node)) "</div>"))
(defblock :code [_ _]
  (let [body (apply str kids)]
    (if (= :math (:lang attrs))
      (str "<span class=\"math\">\\(" (esc body) "\\)</span>")
      (str "<code" id (lang-class attrs) ">" (esc body) "</code>"))))
(defblock :code-block [_ _]
  (let [body (apply str kids)]
    (if (= :math (:lang attrs))
      ;; an id makes a display equation referreable; a stamped :num becomes a
      ;; MathJax \tag so the shown equation number matches what @ref reads
      (str "<div class=\"math-block\"" id ">\\[" (esc body)
           (when (:num attrs) (str "\\tag{" (esc (num-str (:num attrs))) "}")) "\\]</div>")
      (str "<pre" id "><code" (lang-class attrs) ">" (esc body) "</code></pre>"))))
(defblock :figure [ctx level]
  (str "<figure" id "><img src=\"" (esc (:src attrs)) "\" alt=\""
       (esc (:alt attrs)) "\">"
       (when (seq kids) (str "<figcaption>" (emit-seq ctx level kids) "</figcaption>"))
       "</figure>"))
;; a table of rows of cells (@parser/table-rows): its head rows go in <thead>
(defn- head-row? [x] (and (vector? x) (= :row (first x)) (:header (attrs-of x))))
(defblock :table [ctx level]
  (let [[head body] (split-with #(not (and (vector? %) (= :row (first %)) (not (head-row? %)))) kids)]
    (str "<table" id ">"
         (if (some head-row? head)
           (str "<thead>" (emit-seq ctx level head) "</thead><tbody>" (emit-seq ctx level body) "</tbody>")
           (str "<tbody>" (emit-seq ctx level kids) "</tbody>"))
         "</table>")))
(defblock :row [ctx level]
  (str "<tr" id ">" (emit-seq (assoc ctx :head-row (:header attrs)) level kids) "</tr>"))
(defblock :cell [ctx level]
  (let [t (if (:head-row ctx) "th" "td")]
    (str "<" t id ">" (emit-seq (dissoc ctx :head-row) level (content node)) "</" t ">")))
(defblock :caption [ctx level] (str "<caption>" (emit-seq ctx level kids) "</caption>"))
;; a content handler's output (see medl.handlers). :mermaid renders client-side,
;; the same CDN approach as MathJax; an unknown kind falls back to showing source.
(defblock :diagram [_ _]
  (let [body (apply str kids)]
    (if (= :mermaid (:kind attrs))
      (str "<pre class=\"mermaid\"" id ">" (esc body) "</pre>")
      (str "<pre" id "><code>" (esc body) "</code></pre>"))))
;; a cell eval's spliced value — render whatever it holds
(defblock :result  [ctx level] (emit-seq ctx level kids))
;; a surviving :eval is a not-yet-run cell (or eval? was false): show its source
;; rather than drop it silently
(defblock :eval [_ _]
  (if (:id attrs) ""
      (str "<code class=\"eval\">!" (esc (pr-str (last node))) "</code>")))
;; a document's render-mode configuration (@render/modes) — consumed by
;; medl.transform/apply-modes before emission, never shown
(defblock :render-modes [_ _] "")
;; footnotes (@render/footnotes): this backend shows them at the document end, in
;; a [:footnotes …] group of [:footnote {#id} …] entries; `value` keeps each list
;; number equal to the stamped :num the markers show.
(defblock :footnotes [ctx level]
  (str "<section class=\"footnotes\"" id "><ol>" (emit-seq ctx level kids) "</ol></section>"))
(defblock :footnote [ctx level]
  (str "<li class=\"footnote\"" id
       (when-let [n (:num attrs)] (str " value=\"" (esc (num-str n)) "\"")) ">"
       (emit-seq ctx level kids) "</li>"))

;; ---------------------------------------------------------------------------
;; page
;; ---------------------------------------------------------------------------

(def ^:private css "
:root{--ink:#1a1d24;--dim:#5b6472;--rule:#e3e7ee;--accent:#0d7a6e;--bg:#fbfbf9;--code:#f2f4f7}
*{box-sizing:border-box}
html{-webkit-text-size-adjust:100%}
body{margin:0;background:var(--bg);color:var(--ink);
  font:17px/1.7 Charter,'Iowan Old Style',Georgia,'Times New Roman',serif}
.medl{max-width:44rem;margin:0 auto;padding:4rem 1.4rem 8rem;counter-reset:c2}
h1,h2,h3,h4,h5,h6{font-family:'Inter',system-ui,-apple-system,'Segoe UI',sans-serif;
  line-height:1.25;font-weight:700;color:#12141a;letter-spacing:-.01em;margin:2.4em 0 .6em}
h1{font-size:2.35rem;margin:0 0 1.2rem;letter-spacing:-.025em}
h2{font-size:1.55rem;border-bottom:1px solid var(--rule);padding-bottom:.28em}
h3{font-size:1.24rem}h4{font-size:1.08rem}h5,h6{font-size:1rem}
h2{counter-reset:c3}h3{counter-reset:c4}h4{counter-reset:c5}
h2::before{counter-increment:c2;content:counter(c2) '\\2002';color:var(--accent);font-weight:600}
h3::before{counter-increment:c3;content:counter(c2) '.' counter(c3) '\\2002';color:var(--accent);font-weight:600}
h4::before{counter-increment:c4;content:counter(c2) '.' counter(c3) '.' counter(c4) '\\2002';color:var(--accent);font-weight:600}
p{margin:0 0 1.05em}
a{color:var(--accent);text-decoration:none;border-bottom:1px solid rgba(13,122,110,.28)}
a:hover{border-bottom-color:var(--accent)}
a.ref{border-bottom-style:dotted}
.ref.unresolved{color:#b23b3b;border-bottom:1px dashed #b23b3b;cursor:help}
.p.sub{margin-left:1.5em}
.medl-comment{color:#6a737d;font-style:italic;background:#f6f8fa;padding:0 .3em}
.medl-comment::before{content:\";; \"}
.medl-error{color:#b23b3b;border-left:3px solid #b23b3b;padding-left:.5em;white-space:pre-wrap;cursor:help}
.def{margin:0 0 1.05em}.def dfn{font-style:normal;font-weight:700}
.def dfn::after{content:' — '}
strong{font-weight:700}em{font-style:italic}s{color:var(--dim)}
code{font-family:'JetBrains Mono',ui-monospace,SFMono-Regular,Menlo,Consolas,monospace;
  font-size:.86em;background:var(--code);border:1px solid var(--rule);border-radius:4px;padding:.06em .34em}
pre{background:#0f1420;color:#e6edf3;border-radius:10px;padding:1rem 1.15rem;overflow:auto;
  font-size:.85rem;line-height:1.6;margin:0 0 1.4em;border:1px solid #1e2635}
pre code{background:none;border:0;padding:0;color:inherit;font-size:inherit}
ul,ol{margin:0 0 1.05em;padding-left:1.5em}li{margin:.28em 0}
li.task{list-style:none;margin-left:-1.3em}li.task input{margin-right:.5em}
blockquote{margin:0 0 1.4em;padding:.2em 1.1em;border-left:3px solid var(--accent);
  color:#333;background:#f6f8f7;border-radius:0 6px 6px 0}
blockquote cite{display:block;margin-top:.4em;font-size:.9em;color:var(--dim);font-style:normal}
blockquote cite::before{content:'— '}
table{border-collapse:collapse;width:100%;margin:0 0 1.5em;font-size:.94rem}
caption{caption-side:top;text-align:left;color:var(--dim);font-size:.9em;margin-bottom:.5em;font-style:italic}
th,td{border:1px solid var(--rule);padding:.5em .7em;text-align:left}
th{background:#f0f3f6;font-family:'Inter',sans-serif;font-size:.86em;letter-spacing:.02em}
tbody tr:nth-child(even){background:#f8faf9}
figure{margin:0 0 1.6em;text-align:center}
figure img{max-width:100%;border:1px solid var(--rule);border-radius:8px;background:#fff}
figcaption{color:var(--dim);font-size:.9em;margin-top:.5em}
.math-block{overflow-x:auto;margin:0 0 1.3em}
.secnum{color:var(--accent);font-weight:600;margin-right:.15em;font-variant-numeric:tabular-nums}
h2:has(.secnum)::before,h3:has(.secnum)::before,h4:has(.secnum)::before{content:none;counter-increment:none}
.env{margin:0 0 1.4em;padding:.7em 1.1em .2em;background:#f4f6f8;border-left:3px solid var(--accent);border-radius:0 6px 6px 0}
.env-head{font-family:'Inter',system-ui,sans-serif;font-size:.95em;margin:0 0 .45em}
.env-kind{font-weight:700}.env-title{font-style:italic}
.env-proof{background:none;border-left-color:var(--rule)}
.def .env-kind{font-weight:700;color:var(--accent)}
.footnote-ref a{border-bottom:0;font-weight:600}
.footnotes{margin-top:2.6em;border-top:1px solid var(--rule);padding-top:1em;font-size:.88em;color:var(--dim)}
.footnotes ol{padding-left:1.4em}.footnotes li{margin:.35em 0}
@media(max-width:640px){.medl{padding:2.2rem 1.1rem 5rem}h1{font-size:1.9rem}}
")

(def ^:private mermaid-script
  ;; loaded only when the page contains a mermaid diagram — the same
  ;; CDN-script approach as MathJax above
  (str "<script type=\"module\">"
       "import mermaid from 'https://cdn.jsdelivr.net/npm/mermaid@11/dist/mermaid.esm.min.mjs';"
       "mermaid.initialize({startOnLoad:true});"
       "</script>\n"))

(defn- page [title body]
  (str "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n"
       "<meta charset=\"UTF-8\">\n"
       "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
       "<title>" (esc title) "</title>\n"
       "<link rel=\"preconnect\" href=\"https://fonts.googleapis.com\">\n"
       "<link href=\"https://fonts.googleapis.com/css2?family=Inter:wght@400;600;700&family=JetBrains+Mono&display=swap\" rel=\"stylesheet\">\n"
       "<script>window.MathJax={tex:{inlineMath:[['\\\\(','\\\\)']],displayMath:[['\\\\[','\\\\]']]}};</script>\n"
       "<script async src=\"https://cdn.jsdelivr.net/npm/mathjax@3/es5/tex-mml-chtml.js\"></script>\n"
       (when (str/includes? body "class=\"mermaid\"") mermaid-script)
       "<style>" css "</style>\n</head>\n<body>\n"
       "<article class=\"medl\">" body "</article>\n"
       "</body>\n</html>\n"))

(defn modes
  "The render-mode configuration for `tree` (@render/mode-config): each tag's
  `[:render-modes …]` config, then the `:modes` option, merged over this
  backend's (medl.transform/default-modes)."
  [tree opts]
  (t/configure t/default-modes (t/doc-modes tree) (:modes opts)))

(defn prepare
  "The tree a backend emits (@render/pass-order): the evaluation host runs the
  `:eval` blocks against a doc-aware context, then the handlers (medl.handlers),
  then the render-mode pass (medl.transform), with the `:prefix` option. `:eval?
  false` skips evaluation. Public so every backend emits the same tree."
  [tree {:keys [eval? prefix] :or {eval? true} :as opts}]
  (let [tree (-> (if eval? (ev/eval-tree (ev/doc-context tree) tree) tree)
                 h/apply-handlers)]
    (t/apply-modes tree (modes tree opts) {:prefix prefix})))

(defn- gather-footnotes
  "This backend shows `:footnote` blocks at the end, in a `[:footnotes …]`."
  [tree]
  (let [acc  (atom [])
        step (fn step [node]
               (if (and (vector? node) (keyword? (first node)))
                 (into (if (map? (second node)) [(first node) (second node)] [(first node)])
                       (keep (fn [k] (if (and (vector? k) (= :footnote (first k)))
                                       (do (swap! acc conj k) nil)
                                       (step k))))
                       (kids-of node))
                 node))
        tree (step tree)]
    (if (seq @acc) (conj tree (into [:footnotes] @acc)) tree)))

(defn render-children
  "Emit the inner HTML of `tree`'s children with `ctx` at heading depth `level`.
  `ctx` must carry a `:resolve-ref` fn (see anchor-resolver). Public so a backend
  can wrap the body in its own page shell while reusing every block emitter."
  [ctx level tree]
  (emit-seq ctx level (kids-of tree)))

(defn render
  "Render a compiled medl tree to a standalone HTML string, emitting the tree
  `prepare` returns. Options: `:eval?`, `:modes` (tag → config), `:prefix`
  (@render/mode-prefix) and `:show-comments`."
  ([tree] (render tree {}))
  ([tree opts]
   (let [modes  (modes tree opts)
         tree   (gather-footnotes (prepare tree opts))
         labels (collect-labels tree)
         title  (or (q/head-text tree) (:title (attrs-of tree)) "medl document")
         ctx    {:labels labels :resolve-ref (anchor-resolver labels)
                 :env-labels (t/env-labels modes) :seen (atom #{})
                 :show-comments (:show-comments opts)}
         body   (str "<h1>" (esc title) "</h1>"
                     (render-children ctx 2 tree))]
     (page title body))))

;; ---------------------------------------------------------------------------
;; entry point
;; ---------------------------------------------------------------------------

(defn -main
  "Render a medl document to HTML. `in` is a `.clj`/`.edn` tree or a `.medl`
  source; `out` defaults to the input path with an `.html` extension."
  [& [in out]]
  (when-not in
    (println "usage: render <in.clj|in.edn|in.medl> [out.html]")
    (System/exit 2))
  (let [src  (slurp in)
        tree (if (re-find #"\.(medl|md)$" in)
               ((requiring-resolve 'medl.parser/parse) src)
               (edn/read-string src))
        out  (or out (str/replace in #"\.[^.]+$" ".html"))]
    (spit out (render tree))
    (println "wrote" out)))