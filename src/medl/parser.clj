;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.parser
  "Compile medl text into its tree (spec: @parser, @tree).

  Three passes. The line pass classifies every line (@parser/concepts): a block
  line, an attached line or a prose line; fences and bracketed forms that span
  lines are one record. The structure pass nests records by indentation
  (@parser/nest-parent) and groups headings into sections. The block pass joins
  adjacent sibling lines (@parser/join), attaches maps and comments
  (@parser/attached), makes a line's text its block's head or content
  (@parser/line-marker) and reads text in its environment: prose for running
  text, medn inside brackets and braces, Clojure in an `:eval` form. A last pass
  makes the tree satisfy @tree (@parser/parse-valid).

  `parse` returns the tree; `parse*` returns {:tree :diagnostics}, each
  diagnostic {:line :col :severity :message}, 0-based like LSP positions."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

;; ---------------------------------------------------------------------------
;; diagnostics and positions
;; ---------------------------------------------------------------------------

(def ^:private ^:dynamic *diags* nil)

(def ^:private ^:dynamic *glued*
  "An atom of the glued `@name`s read as text (@parser/ref-glued-report)."
  nil)

(def ^:private ^:dynamic *src-lines* [])

;; Where a block was read from rides on the tree as metadata, which leaves the
;; tree's value unchanged (@tree/tree-plain): `::range` [[line col] [line col]],
;; a reference's `::targets`, one range per target, the `::id-range` of the
;; token that names an `:id`, and a section heading's `::heading`.

(defn- diag!
  ([pos message] (diag! pos 2 message))
  ([[line col] severity message]
   (when *diags* (swap! *diags* conj {:line line :col col :severity severity :message message}))))

(defn- text-pos
  "index → [line col] for a text that starts at [line col] and may span lines."
  [s [line col]]
  (fn [i]
    (let [i (min i (count s))]
      (loop [j 0, l line, c col]
        (cond (>= j i) [l c]
              (= \newline (.charAt ^String s j)) (recur (inc j) (inc l) 0)
              :else (recur (inc j) l (inc c)))))))

(defn- shift-pos [pos k] (fn [i] (pos (+ i k))))

(defn- error-block
  "An unreadable part (@parser/parse-total): kept in place as source, reported."
  [pos message source]
  (diag! pos 1 message)
  [:error {:message message} (str/trim source)])

;; ---------------------------------------------------------------------------
;; blocks and attribute maps
;; ---------------------------------------------------------------------------

(defn- attrs-of [b] (if (map? (second b)) (second b) {}))
(defn- kids-of [b] (if (map? (second b)) (drop 2 b) (rest b)))

(defn- make-block [tag attrs kids]
  (let [b (into (if (seq attrs) [tag attrs] [tag]) kids)]
    (if-let [r (and (contains? attrs :id) (::id-range (meta attrs)))]
      (with-meta b {::id-range r})
      b)))

(defn- merge-into
  "Merge `m` into the attribute map `attrs`: the first written wins, and each
  repeated key is reported (@parser/attrs-conflict)."
  [attrs m pos]
  (let [res (reduce-kv (fn [a k v]
                         (if (contains? a k)
                           (do (when pos (diag! pos (str "attribute " k " given twice; the first is kept")))
                               a)
                           (assoc a k v)))
                       attrs m)]
    (if-let [r (and (contains? m :id) (not (contains? attrs :id)) (::id-range (meta m)))]
      (vary-meta res assoc ::id-range r)
      res)))

(defn- merge-block [b m pos]
  (if (empty? m)
    b
    (let [b' (make-block (first b) (merge-into (attrs-of b) m pos) (kids-of b))]
      (with-meta b' (merge (meta b) (meta b'))))))

;; ---------------------------------------------------------------------------
;; lexical scanning
;; ---------------------------------------------------------------------------

(defn- ws? [c] (or (Character/isWhitespace (char c)) (= c \,)))

(def ^:private terminators #{\( \) \[ \] \{ \} \" \;})

(defn- token-end [^String s i]
  (let [n (count s)]
    (loop [j i]
      (if (and (< j n) (let [c (.charAt s j)] (not (or (ws? c) (terminators c)))))
        (recur (inc j))
        j))))

(defn- string-end
  "Index after the string literal opening at `i`, or nil when it never closes."
  [^String s i]
  (let [n (count s)]
    (loop [j (inc i)]
      (when (< j n)
        (case (.charAt s j)
          \\ (recur (+ j 2))
          \" (inc j)
          (recur (inc j)))))))

(defn- run-length [^String s i c]
  (loop [j i] (if (and (< j (count s)) (= c (.charAt s j))) (recur (inc j)) (- j i))))

(defn- code-span-end
  "Index after the code span whose backtick run opens at `i`, or nil."
  [^String s i]
  (let [m (run-length s i \`)
        fence (apply str (repeat m \`))]
    (loop [from (+ i m)]
      (let [k (str/index-of s fence from)]
        (cond (nil? k) nil
              (= m (run-length s k \`)) (+ k m)
              :else (recur (+ k (run-length s k \`))))))))

(defn- code-body
  "The text of a code span between its backtick runs: one space of padding on
  each side is dropped when both are there and the text is not all spaces."
  [raw]
  (if (and (> (count raw) 1) (str/starts-with? raw " ") (str/ends-with? raw " ") (not (str/blank? raw)))
    (subs raw 1 (dec (count raw)))
    raw))

(defn- boundary? [^String s i]
  (or (>= i (count s)) (let [c (.charAt s i)] (or (ws? c) (terminators c)))))

(defn- token-start? [^String s i]
  (or (zero? i) (let [c (.charAt s (dec i))] (or (ws? c) (#{\( \[ \{} c)))))

(defn- math-span-end
  "Index after a medn `$…$` opening at `i`: it closes at a `$` followed by a
  token boundary (@parser/medn-content); nil when it never does."
  [^String s i]
  (loop [k (inc i)]
    (when-let [k (str/index-of s "$" k)]
      (if (boundary? s (inc k)) (inc k) (recur (inc k))))))

(defn- balanced-end
  "Index after the bracket that closes the one at `i`, honouring strings,
  character literals and `;` comments, and in medn code and math spans; nil when
  it never closes or closes with the wrong bracket."
  ([s i] (balanced-end s i :medn))
  ([^String s i mode]
   (let [n (count s)]
     (loop [j i, stack ()]
       (when (< j n)
         (let [c (.charAt s j)]
           (cond
             (= c \") (when-let [e (string-end s j)] (recur e stack))
             (= c \\) (recur (+ j 2) stack)
             (= c \;) (recur (or (str/index-of s "\n" j) n) stack)
             (and (= mode :medn) (= c \`)) (recur (or (code-span-end s j) (inc j)) stack)
             (and (= mode :medn) (= c \$) (token-start? s j)) (recur (or (math-span-end s j) (inc j)) stack)
             (#{\( \[ \{} c) (recur (inc j) (conj stack ({\( \) \[ \] \{ \}} c)))
             (#{\) \] \}} c) (cond (not= c (first stack)) nil
                                   (= 1 (count stack)) (inc j)
                                   :else (recur (inc j) (rest stack)))
             :else (recur (inc j) stack))))))))

(defn- skip-ws [^String s i]
  (let [n (count s)]
    (loop [j i]
      (cond (>= j n) j
            (ws? (.charAt s j)) (recur (inc j))
            ;; a single `;` is an EDN comment; `;;` is a medl comment, an item
            (and (= \; (.charAt s j)) (not (and (< (inc j) n) (= \; (.charAt s (inc j))))))
            (recur (or (str/index-of s "\n" j) n))
            :else j))))

(defn- form-end
  "Index after the one form starting at `i`, read lexically as EDN or (`mode`
  :clj) Clojure; nil when it does not end."
  [^String s i mode]
  (let [n (count s)]
    (when (< i n)
      (let [c (.charAt s i)]
        (cond
          (#{\( \[ \{} c) (balanced-end s i mode)
          (= c \") (string-end s i)
          (= c \\) (token-end s (min n (+ i 2)))
          (= c \#) (let [d (when (< (inc i) n) (.charAt s (inc i)))]
                     (cond (#{\{ \(} d) (balanced-end s (inc i) mode)
                           (= d \") (string-end s (inc i))
                           (#{\_ \' \?} d) (let [j (if (= d \?) (+ i 2) (+ i 2))]
                                            (if (and (= d \?) (< j n) (= \( (.charAt s j)))
                                              (balanced-end s j mode)
                                              (form-end s (skip-ws s j) mode)))
                           (= d \#) (token-end s (+ i 2))
                           :else (let [t (token-end s (inc i))]   ; #tag form
                                   (form-end s (skip-ws s t) mode))))
          (#{\' \@ \^} c) (form-end s (skip-ws s (inc i)) mode)
          (and (= mode :clj) (= c \`)) (form-end s (skip-ws s (inc i)) mode)
          (and (= mode :clj) (= c \~)) (let [j (if (and (< (inc i) n) (= \@ (.charAt s (inc i)))) (+ i 2) (inc i))]
                                         (form-end s (skip-ws s j) mode))
          :else (let [e (token-end s i)] (when (> e i) e)))))))

(defn- read-edn [s]
  (edn/read-string {:default tagged-literal} s))

(defn- read-clj
  "The form of an `:eval`, read as Clojure and handed on unevaluated
  (@parser/eval-form)."
  [s]
  (binding [*read-eval* false] (read-string s)))

;; ---------------------------------------------------------------------------
;; references (@parser/refs)
;; ---------------------------------------------------------------------------

(def ^:private ref-name-re #"^[A-Za-z][A-Za-z0-9/_-]*(?:\.[A-Za-z0-9/_-]+)*")
(def ^:private attr-sel-re #"^:([A-Za-z][A-Za-z0-9*+!?_-]*)")
(def ^:private trailing-punct #"[.,;:!?)\]}\"']+$")

(defn- name->kw
  "A reference name → its target keyword; `path/to/doc/id` keeps `doc/id`."
  [s]
  (if (str/includes? s "/")
    (let [segs (str/split s #"/")] (keyword (last (butlast segs)) (last segs)))
    (keyword s)))

(defn- ref-start?
  "Is the `@` at `i` a reference, not part of a word (an e-mail address)?"
  [^String s i]
  (or (zero? i)
      (let [p (.charAt s (dec i))]
        (not (or (Character/isLetterOrDigit p) (#{\/ \. \_ \-} p))))))

(defn- read-display
  "The display selector after a reference at `i` (@parser/ref-display):
  [display end]. `|word` gives `:word`, keeping sentence punctuation outside
  (@parser/ref-punctuation); `|\"alias\"` gives the string."
  [^String s i]
  (let [after (subs s i)]
    (cond
      (str/starts-with? after "|\"")
      (if-let [e (string-end s (inc i))] [(read-edn (subs s (inc i) e)) e] [nil i])

      (str/starts-with? after "|")
      (let [w  (second (re-find #"^\|([^\s\]}{\[(\"]+)" after))
            w' (some-> w (str/replace trailing-punct ""))]
        (if (seq w') [(keyword w') (+ i 1 (count w'))] [nil i]))

      (re-find attr-sel-re after)
      (let [[m a] (re-find attr-sel-re after)] [(keyword a) (+ i (count m))])

      :else [nil i])))

(defn- read-bare-ref
  "`@name` and its display at `i` → [ref end], or nil (@parser/ref-at)."
  [^String s i pos]
  (when-let [nm (re-find ref-name-re (subs s (inc i)))]
    (let [te (+ i 1 (count nm))
          [display e] (read-display s te)]
      [(with-meta (make-block :ref (when display {:display display}) [(name->kw nm)])
         {::range [(pos i) (pos e)] ::targets [[(pos i) (pos te)]]})
       e])))

(def ^:private glued-name-re #"^[A-Za-z][A-Za-z0-9.*+!_?$%&=<>:#/'-]*")

(defn- glued-name
  "The name after a glued `@` at `i` (@parser/ref-glued-report): the characters
  a keyword name takes, without a trailing run of @parser/ref-punctuation."
  [^String s i]
  (some-> (re-find glued-name-re (subs s (inc i))) (str/replace trailing-punct "") not-empty))

(declare read-item)

(defn- read-ref-group
  "`[@a @b …]` at `i`, read in medn (@parser/ref-group): [ref end]. A map in
  the group is the reference's attribute map; `|alias text` sets its display."
  [^String s i pos]
  (let [n (count s)]
    (loop [j (skip-ws s (inc i)), targets [], ranges [], attrs {}, display nil]
      (when (>= j n) (throw (ex-info "unclosed reference group" {::at j})))
      (let [c (.charAt s j)]
        (cond
          (= c \]) [(with-meta (make-block :ref (cond-> attrs display (assoc :display display)) targets)
                      {::range [(pos i) (pos (inc j))] ::targets ranges})
                    (inc j)]
          (= c \@)
          (let [nm (or (re-find ref-name-re (subs s (inc j)))
                       (throw (ex-info "a reference needs a name after @" {::at j})))
                e  (+ j 1 (count nm))]
            (recur (skip-ws s e) (conj targets (name->kw nm)) (conj ranges [(pos j) (pos e)]) attrs display))
          (= c \|)
          (if (and (< (inc j) n) (= \" (.charAt s (inc j))))
            (let [e (or (string-end s (inc j)) (throw (ex-info "unclosed string" {::at j})))]
              (recur (skip-ws s e) targets ranges attrs (read-edn (subs s (inc j) e))))
            (let [stop (or (some #(when (#{\] \{} (.charAt s %)) %) (range (inc j) n)) n)]
              (recur stop targets ranges attrs (str/trim (subs s (inc j) stop)))))
          (= c \{)
          (let [[{:keys [role v]} e] (read-item s j pos)]
            (recur (skip-ws s e) targets ranges (merge-into attrs (if (= role :prop) v {}) (pos j)) display))
          :else (throw (ex-info (str "unexpected " c " in a reference group") {::at j})))))))

;; ---------------------------------------------------------------------------
;; medn (@parser/medn-rules)
;; ---------------------------------------------------------------------------

(defn- block? [x] (and (vector? x) (keyword? (first x))))

(defn- role-of
  "An item's role, by its kind alone (@parser/roles)."
  [v]
  (cond (map? v) :prop
        (or (string? v) (block? v)) :content
        :else :data))

(defn- id-name? [nm]
  (and (re-matches #"[A-Za-z][A-Za-z0-9._*+!?-]*" nm) (not (#{"inst" "uuid"} nm))))

(declare read-block-or-vector)

(defn- read-items
  "Items from `i` up to the closing `close`: [[item …] end]."
  [^String s i close pos]
  (loop [j (skip-ws s i), items []]
    (cond
      (>= j (count s)) (throw (ex-info (str "unclosed, expected " close) {::at i}))
      (= close (.charAt s j)) [items (inc j)]
      :else (let [[item e] (read-item s j pos)]
              (recur (skip-ws s e) (conj items (assoc item :at j :src (subs s j e))))))))

(defn- property-error [pos {:keys [at src]}]
  (error-block (pos at) "a property belongs in a block or a map" src))

(defn- data-elements
  "The elements of a vector, list or set: a shorthand property here produces an
  `:error` block (@parser/medn-props)."
  [items pos]
  (vec (for [{:keys [role v shorthand] :as it} items
             :when (not= role :discard)]
         (if (and (= role :prop) shorthand) (property-error pos it) v))))

(defn- read-map-items
  "A map's items: `#name` and `.name` merge wherever they stand, and every other
  item, a map included, is a key or a value as in EDN (@parser/medn-props)."
  [items pos]
  (loop [items items, m {}, pending ::none]
    (if-let [{:keys [role v shorthand at] :as it} (first items)]
      (cond
        (= role :discard) (recur (rest items) m pending)
        (and (= role :prop) shorthand) (recur (rest items) (merge-into m v (pos at)) pending)
        (= pending ::none) (recur (rest items) m v)
        :else (recur (rest items)
                     (merge-into m (cond-> {pending v}
                                     (and (= :id pending) (keyword? v))
                                     (with-meta {::id-range [(pos at) (pos (+ at (count (:src it))))]}))
                                 (pos at))
                     ::none))
      (if (= pending ::none)
        m
        (throw (ex-info "a map needs a value for every key" {::at (:at (first items) 0)}))))))

(defn- read-item
  "One medn item at `i`: [{:role :prop|:content|:data|:discard, :v value} end]."
  [^String s i pos]
  (let [n (count s)
        c (.charAt s i)
        d (when (< (inc i) n) (.charAt s (inc i)))]
    (cond
      (= c \") (let [e (or (string-end s i) (throw (ex-info "unclosed string" {::at i})))]
                 [{:role :content :v (read-edn (subs s i e))} e])
      (= c \[) (read-block-or-vector s i pos)
      (= c \() (let [[items e] (read-items s (inc i) \) pos)]
                 [{:role :data :v (apply list (data-elements items pos))} e])
      (= c \{) (let [[items e] (read-items s (inc i) \} pos)]
                 [{:role :prop :v (read-map-items items pos)} e])
      (= c \#)
      (cond
        (= d \{) (let [[items e] (read-items s (+ i 2) \} pos)]
                   [{:role :data :v (set (data-elements items pos))} e])
        (= d \_) (let [j (skip-ws s (+ i 2))
                       [_ e] (read-item s j pos)]
                   [{:role :discard} e])
        (= d \#) (let [e (token-end s i)] [{:role :data :v (read-edn (subs s i e))} e])
        :else
        (let [t  (token-end s (inc i))
              nm (subs s (inc i) t)]
          (cond
            (and (seq nm) (not (str/includes? nm "/")) (id-name? nm))
            [{:role :prop :v (with-meta {:id (keyword nm)} {::id-range [(pos i) (pos t)]}) :shorthand true} t]
            (seq nm)
            (let [e (or (form-end s i :medn) (throw (ex-info (str "#" nm " needs a form") {::at i})))]
              [{:role :data :v (read-edn (subs s i e))} e])
            :else (throw (ex-info "unreadable #" {::at i})))))
      (= c \') (let [j (skip-ws s (inc i))
                     e (or (form-end s j :medn) (throw (ex-info "' needs a form" {::at i})))
                     v (read-edn (subs s j e))]
                 [{:role (role-of v) :v v} e])
      (and (= c \$) (math-span-end s i))
      (let [e (math-span-end s i)]
        [{:role :content :v [:code {:lang :math} (subs s (inc i) (dec e))]} e])
      (= c \`) (let [e (or (code-span-end s i) (throw (ex-info "unclosed code span" {::at i})))
                     m (run-length s i \`)]
                 [{:role :content :v [:code (code-body (subs s (+ i m) (- e m)))]} e])
      (= c \@) (if-let [[r e] (read-bare-ref s i pos)]
                 [{:role :content :v r} e]
                 (throw (ex-info "a reference needs a name after @" {::at i})))
      (and (= c \.) d (Character/isLetter (char d)))
      (let [e (token-end s (inc i))]
        [{:role :prop :v {(keyword (subs s (inc i) e)) true} :shorthand true} e])
      (and (= c \;) (= d \;))
      (let [e (or (str/index-of s "\n" i) n)]
        [{:role :content :v [:comment (str/trim (subs s (+ i 2) e))]} e])
      (#{\) \] \}} c) (throw (ex-info (str "unexpected " c) {::at i}))
      :else (let [e (form-end s i :medn)]
              (when (or (nil? e) (= e i)) (throw (ex-info (str "unreadable " c) {::at i})))
              [{:role :data :v (read-edn (subs s i e))} e]))))

(defn- block-from-items
  "A block from its tag and items (@parser/medn-props): properties merge into
  the attribute map wherever they stand, every other item is a child."
  [tag items pos]
  (loop [items items, attrs {}, kids []]
    (if-let [{:keys [role v at]} (first items)]
      (case role
        :discard (recur (rest items) attrs kids)
        :prop    (recur (rest items) (merge-into attrs v (pos at)) kids)
        (recur (rest items) attrs (conj kids v)))
      (make-block tag attrs kids))))

(defn- read-eval-block
  "`[:eval …]`: its properties read in medn, its form in Clojure
  (@parser/eval-form)."
  [^String s i j pos]
  (loop [j (skip-ws s j), attrs {}, kids []]
    (when (>= j (count s)) (throw (ex-info "unclosed [:eval" {::at i})))
    (let [c (.charAt s j)]
      (cond
        (= c \]) [{:role :content :v (make-block :eval attrs kids)} (inc j)]
        (or (= c \{) (and (= c \#) (re-find #"^#[A-Za-z]" (subs s j))) (and (= c \.) (re-find #"^\.[A-Za-z]" (subs s j))))
        (let [[{:keys [role v]} e] (read-item s j pos)]
          (if (= role :prop)
            (recur (skip-ws s e) (merge-into attrs v (pos j)) kids)
            (recur (skip-ws s e) attrs (conj kids v))))
        :else
        (let [e (or (form-end s j :clj) (throw (ex-info "unreadable :eval form" {::at j})))]
          (recur (skip-ws s e) attrs (conj kids (read-clj (subs s j e)))))))))

(defn- read-block-or-vector [^String s i pos]
  (let [j (skip-ws s (inc i))]
    (cond
      (and (< j (count s)) (= \@ (.charAt s j)))
      (let [[r e] (read-ref-group s i pos)] [{:role :content :v r} e])

      (re-find #"^:eval[\s\]]" (subs s j (min (count s) (+ j 7))))
      (read-eval-block s i (+ j 5) pos)

      :else
      (let [[items e] (read-items s (inc i) \] pos)
            [head & more] items]
        (if (and head (= :data (:role head)) (keyword? (:v head)))
          [{:role :content
            :v (vary-meta (block-from-items (:v head) more pos) assoc
                          ::range [(pos i) (pos e)]
                          ;; a reference written in medn: each target is its keyword
                          ::targets (when (= :ref (:v head))
                                      (vec (for [{:keys [role v at src]} more
                                                 :when (and (= :data role) (keyword? v))]
                                             [(pos at) (pos (+ at (count src)))]))))}
           e]
          [{:role :data :v (data-elements items pos)} e])))))

(defn- read-medn
  "Read the medn form at `i` of `s`: [value role end]; throws ex-info carrying
  ::at on a form it cannot read."
  [s i pos]
  (let [[{:keys [role v]} e] (read-item s i pos)] [v role e]))

(defn- error-message [e]
  (or (ex-message e) (str e)))

;; ---------------------------------------------------------------------------
;; comments (@parser/comments)
;; ---------------------------------------------------------------------------

(defn- comment-start
  "Index of the `;;` opening a comment on line `s`, or nil: at the line start or
  after whitespace, never in a code span, a `$…$` span or a string in a form."
  [^String s]
  (let [n (count s)]
    (loop [i 0, code false, math false, in-str false, depth 0]
      (when (< (inc i) n)
        (let [c (.charAt s i)]
          (cond
            in-str (cond (= c \\) (recur (+ i 2) code math true depth)
                         (= c \") (recur (inc i) code math false depth)
                         :else (recur (inc i) code math true depth))
            code (recur (inc i) (not= c \`) math false depth)
            (= c \`) (recur (inc i) true math false depth)
            math (recur (inc i) false (not= c \$) false depth)
            (= c \$) (recur (inc i) false true false depth)
            (and (= c \") (pos? depth)) (recur (inc i) false false true depth)
            (#{\[ \{ \(} c) (recur (inc i) false false false (inc depth))
            (#{\] \} \)} c) (recur (inc i) false false false (max 0 (dec depth)))
            (and (= c \;) (= (.charAt s (inc i)) \;)
                 (or (zero? i) (Character/isWhitespace (.charAt s (dec i)))))
            i
            :else (recur (inc i) false false false depth)))))))

(defn- split-comment
  "[text comment] of a line: the text before a `;;` comment, right-trimmed, and
  the comment's text, or [s nil]."
  [s]
  (if-let [k (comment-start s)]
    [(str/trimr (subs s 0 k)) (str/trim (subs s (+ k 2)))]
    [s nil]))

;; ---------------------------------------------------------------------------
;; prose (@parser/inlines, @parser/edn-in-prose)
;; ---------------------------------------------------------------------------

(defn- word-char? [c] (or (Character/isLetterOrDigit (char c)) (= c \_)))

(defn- char-at [^String s i] (when (and (>= i 0) (< i (count s))) (.charAt s i)))

(defn- opens?
  "May the delimiter `d` at `i` open? It must be followed by a non-space, and an
  underscore must not follow a letter or digit (@parser/underscore-intraword)."
  [s i d]
  (let [nxt (char-at s (+ i (count d)))
        prv (char-at s (dec i))]
    (and nxt (not (Character/isWhitespace (char nxt)))
         (not (and (= \_ (first d)) prv (word-char? prv))))))

(defn- closes? [s j d]
  (let [prv (char-at s (dec j))
        nxt (char-at s (+ j (count d)))]
    (and prv (not (Character/isWhitespace (char prv)))
         (not (and (= \_ (first d)) nxt (word-char? nxt))))))

(defn- find-close
  "Index of the partner closing the delimiter `d`, searching from `from`; code
  spans and escapes are skipped, and a doubled delimiter inside a single one is
  nested emphasis, not its partner."
  [^String s from d]
  (let [n (count s), dbl (str d d)]
    (loop [j from]
      (when (< j n)
        (let [c (.charAt s j)]
          (cond
            (= c \\) (recur (+ j 2))
            (= c \`) (recur (or (code-span-end s j) (inc j)))
            (and (= 1 (count d)) (.startsWith s dbl (int j))) (recur (+ j 2))
            (and (.startsWith s ^String d (int j)) (closes? s j d)) j
            :else (recur (inc j))))))))

(def ^:private emphasis
  [["**" :b] ["__" :b] ["~~" :s] ["*" :i] ["_" :i]])

(defn- ascii-punct? [c] (and c (re-matches #"[!-/:-@\[-`{-~]" (str c))))

(defn- link-end
  "For `[text](url)` at `i`: [text-end url-start url-end] or nil."
  [^String s i]
  (let [n (count s)
        rb (loop [j (inc i), depth 1]
             (when (< j n)
               (case (.charAt s j)
                 \\ (recur (+ j 2) depth)
                 \[ (recur (inc j) (inc depth))
                 \] (if (= 1 depth) j (recur (inc j) (dec depth)))
                 (recur (inc j) depth))))]
    (when (and rb (= \( (char-at s (inc rb))))
      (when-let [rp (str/index-of s ")" (+ rb 2))]
        [rb (+ rb 2) rp]))))

(defn- prose-map-start?
  "Does the `{` at `i` open a @parser/prose-map: is its first item a keyword,
  a `#name` or a `.name`?"
  [^String s i]
  (let [j (skip-ws s (inc i))]
    (boolean (re-find #"^(?::[^\s,;()\[\]{}\"]|#[A-Za-z]|\.[A-Za-z])" (subs s j)))))

(declare inline)

(defn- flush-text [^StringBuilder sb out]
  (if (pos? (.length sb))
    (let [t (.toString sb)] (.setLength sb 0) (conj out t))
    out))

(defn- drop-trailing-space
  "Before an enclosing map is taken out, the space that led to it goes too."
  [^StringBuilder sb out]
  (if (pos? (.length sb))
    (let [t (str/trimr (.toString sb))] (.setLength sb 0) (.append sb t) out)
    (if (string? (peek out)) (conj (pop out) (str/trimr (peek out))) out)))

(defn- tidy
  "Merge adjacent strings and trim the ends of an inline run."
  [kids]
  (let [merged (reduce (fn [acc k]
                         (if (and (string? k) (string? (peek acc)))
                           (conj (pop acc) (str (peek acc) k))
                           (conj acc k)))
                       [] kids)
        merged (if (string? (first merged)) (assoc merged 0 (str/triml (first merged))) merged)
        merged (if (string? (peek merged)) (conj (pop merged) (str/trimr (peek merged))) merged)]
    (vec (remove #(= "" %) merged))))

(defn- inline
  "Read prose `s` (@parser/prose): {:kids [...] :attrs [[map pos] …]}, the
  attrs being the maps written in it for the enclosing block
  (@parser/attrs-enclosing). `comments` are the comment texts `s` holds as
  \\u0001k\\u0002 markers. `pos` maps an index of `s` to [line col]."
  ([s pos] (inline s pos []))
  ([^String s pos comments]
   (let [n  (count s)
         sb (StringBuilder.)]
     (loop [i 0, out [], attrs [], glue -1]
       (if (>= i n)
         {:kids (tidy (flush-text sb out)) :attrs attrs}
         (let [c (.charAt s i)
               emit (fn [node e] [(conj (flush-text sb out) node) e])]
           (cond
             ;; a comment marker left by the line pass (@parser/comment-place)
             (= c \u0001)
             (let [k (str/index-of s "\u0002" i)]
               (recur (inc k) (conj (flush-text sb out) [:comment (nth comments (parse-long (subs s (inc i) k)))]) attrs -1))

             ;; an escape: the character alone, as text (@parser/edn-escape)
             (and (= c \\) (ascii-punct? (char-at s (inc i))))
             (do (.append sb (char-at s (inc i))) (recur (+ i 2) out attrs glue))

             (= c \`)
             (if-let [e (code-span-end s i)]
               (let [m    (run-length s i \`)
                     [out e] (emit [:code (code-body (subs s (+ i m) (- e m)))] e)]
                 (recur e out attrs e))
               (let [m (run-length s i \`)]
                 (diag! (pos i) (str "unclosed " (apply str (repeat m \`)) "; read as text"))
                 (.append sb (subs s i (+ i m)))
                 (recur (+ i m) out attrs glue)))

             (= c \$)
             (if-let [k (loop [k (inc i)]
                          (when-let [k (str/index-of s "$" k)]
                            (if (= \\ (char-at s (dec k))) (recur (inc k)) k)))]
               (let [[out e] (emit [:code {:lang :math} (subs s (inc i) k)] (inc k))]
                 (recur e out attrs e))
               (do (diag! (pos i) "unclosed $; read as text")
                   (.append sb c)
                   (recur (inc i) out attrs glue)))

             (#{\* \_ \~} c)
             (let [[d tag] (some (fn [[d _ :as e]] (when (.startsWith s ^String d (int i)) e)) emphasis)]
               (cond
                 (or (nil? d) (not (opens? s i d)))
                 (do (.append sb (if d d c)) (recur (+ i (if d (count d) 1)) out attrs glue))
                 :else
                 (if-let [k (find-close s (+ i (count d)) d)]
                   (let [inner (inline (subs s (+ i (count d)) k) (shift-pos pos (+ i (count d))) comments)
                         node  (reduce (fn [b [m p]] (merge-block b m p))
                                       (make-block tag nil (:kids inner)) (:attrs inner))
                         [out e] (emit node (+ k (count d)))]
                     (recur e out attrs e))
                   (do (diag! (pos i) (str "unclosed " d "; read as text"))
                       (.append sb d)
                       (recur (+ i (count d)) out attrs glue)))))

             (= c \[)
             (let [j  (loop [j (inc i)] (if (= \space (char-at s j)) (recur (inc j)) j))
                   cj (char-at s j)]
               (cond
                 ;; a block, or a reference group, read in medn (@parser/edn-block)
                 (or (and (= cj \:) (char-at s (inc j)) (re-matches #"[A-Za-z]" (str (char-at s (inc j)))))
                     (= cj \@))
                 (if-let [e (balanced-end s i)]
                   (let [node (try (first (read-medn s i pos))
                                   (catch clojure.lang.ExceptionInfo ex
                                     (error-block (pos (or (::at (ex-data ex)) i)) (error-message ex) (subs s i e)))
                                   (catch Exception ex
                                     (error-block (pos i) (error-message ex) (subs s i e))))
                         [out e] (emit node e)]
                     (recur e out attrs e))
                   (do (.append sb c) (recur (inc i) out attrs glue)))

                 (link-end s i)
                 (let [[rb us ue] (link-end s i)
                       inner (inline (subs s (inc i) rb) (shift-pos pos (inc i)) comments)
                       node  (reduce (fn [b [m p]] (merge-block b m p))
                                     (make-block :link {:href (subs s us ue)} (:kids inner)) (:attrs inner))
                       [out e] (emit node (inc ue))]
                   (recur e out attrs e))

                 :else (do (.append sb c) (recur (inc i) out attrs glue))))

             ;; a prose map (@parser/prose-map); any other brace stays text (@parser/edn-text)
             (and (= c \{) (prose-map-start? s i))
             (if-let [e (balanced-end s i)]
               (let [res (try (let [[v role] (read-medn s i pos)]
                                (if (= role :prop) {:map v} {:error "not a map"}))
                              (catch Exception ex {:error (error-message ex)}))]
                 (cond
                   (:error res)
                   (let [[out e'] (emit (error-block (pos i) (:error res) (subs s i e)) e)]
                     (recur e' out attrs e'))
                   ;; glued to the inline block before it (@parser/attrs-glued)
                   (and (= glue i) (vector? (peek out)))
                   (recur e (conj (pop out) (merge-block (peek out) (:map res) (pos i))) attrs e)
                   :else
                   (let [out (drop-trailing-space sb out)]
                     (recur e out (conj attrs [(:map res) (pos i)]) glue))))
               (do (.append sb c) (recur (inc i) out attrs glue)))

             (and (= c \@) (ref-start? s i) (read-bare-ref s i pos))
             (let [[node e] (read-bare-ref s i pos)
                   [out e] (emit node e)]
               (recur e out attrs e))

             ;; a glued `@name` stays text, and is reported (@parser/ref-glued-report)
             (and (= c \@) (not (ref-start? s i)) (glued-name s i))
             (let [nm (glued-name s i), [line col] (pos i)]
               (when *glued* (swap! *glued* conj {:line line :col col :name nm}))
               (.append sb c)
               (recur (inc i) out attrs glue))

             (and (= c \!) (= \( (char-at s (inc i))))
             (if-let [e (balanced-end s (inc i) :clj)]
               (let [node (try [:eval (read-clj (subs s (inc i) e))]
                               (catch Exception ex (error-block (pos i) (error-message ex) (subs s i e))))
                     [out e] (emit node e)]
                 (recur e out attrs e))
               (do (diag! (pos i) "unclosed !(; read as text")
                   (.append sb "!(")
                   (recur (+ i 2) out attrs glue)))

             :else (do (.append sb c) (recur (inc i) out attrs glue)))))))))


;; ---------------------------------------------------------------------------
;; the line pass
;; ---------------------------------------------------------------------------

(def ^:private tab-width 4)

(defn- indent-of
  "[columns chars] of a line's indentation, a tab advancing to the next multiple
  of 4 (@parser/nest-columns)."
  [^String l]
  (loop [i 0, col 0]
    (if (< i (count l))
      (case (.charAt l i)
        \space (recur (inc i) (inc col))
        \tab   (recur (inc i) (* tab-width (inc (quot col tab-width))))
        [col i])
      [col i])))

(defn- extend-form
  "Join lines from `i` until the bracket opening at column `c0` of line `i`
  closes: [text end-index last-line], or nil when it never closes."
  [lines i c0 mode]
  (let [n (count lines)]
    (loop [j i, text (subs (nth lines i) c0)]
      (if-let [e (balanced-end text 0 mode)]
        [text e j]
        (when (< (inc j) n)
          (recur (inc j) (str text "\n" (nth lines (inc j)))))))))

(defn- row-cells
  "The cells of a table row: split at `|` outside code spans and escapes."
  [^String t]
  (let [n (count t)]
    (loop [j 1, start 1, cells []]
      (cond
        (>= j (dec n)) (conj cells [start (subs t start (dec n))])
        (= \\ (.charAt t j)) (recur (+ j 2) start cells)
        (= \` (.charAt t j)) (recur (or (code-span-end t j) (inc j)) start cells)
        (= \| (.charAt t j)) (recur (inc j) (inc j) (conj cells [start (subs t start j)]))
        :else (recur (inc j) start cells)))))

(defn- classify
  "Records for `lines`, from line `i`: the kind of each line, with what it
  carries. Multi-line records (fences, `$$`, forms, maps) consume their lines."
  [lines]
  (let [n (count lines)]
    (loop [i 0, out []]
      (if (>= i n)
        out
        (let [l (nth lines i)
              [indent c0] (indent-of l)
              t   (subs l c0)
              rec {:indent indent :line i :col c0}]
          (cond
            (str/blank? l) (recur (inc i) (conj out {:kind :blank :line i}))

            ;; a fence: three backticks and a language, or `$$` alone (@parser/fence)
            (or (str/starts-with? t "```") (= "$$" (str/trimr t)))
            (let [math? (str/starts-with? t "$$")
                  delim (if math? "$$" "```")
                  info  (if math? "" (str/trim (subs t 3)))
                  brace (str/index-of info "{")
                  lang  (if math? "math" (str/trim (if brace (subs info 0 brace) info)))
                  closes? (fn [l] (if math? (= "$$" (str/trim l)) (str/starts-with? (str/triml l) delim)))
                  close (or (some #(when (closes? (nth lines %)) %) (range (inc i) n)) n)
                  strip (fn [bl] (let [[_ k] (indent-of bl)] (subs bl (min k c0))))
                  body  (str/join "\n" (map strip (subvec lines (inc i) (min close n))))]
              (recur (inc close)
                     (conj out (assoc rec :kind :fence :lang (when (seq lang) (keyword lang))
                                      :info (when brace (subs info brace)) :info-col (when brace (+ c0 3 (str/index-of (subs t 3) "{")))
                                      :body body :last close))))

            (re-matches #"(#+)\s+.*" t)
            (let [[_ hashes title] (re-matches #"(#+)\s+(.*)" t)
                  [title note] (split-comment title)]
              (recur (inc i) (conj out (assoc rec :kind :heading :level (count hashes) :text title
                                              :text-col (+ c0 (- (count t) (count (str/triml (subs t (count hashes))))))
                                              :comment note))))

            (str/starts-with? t ";;")
            (recur (inc i) (conj out (assoc rec :kind :comment :text (str/trim (subs t 2)))))

            ;; a balanced `{…}` alone that starts like a prose map is an attached
            ;; line (@parser/attached-line); any other is prose (@parser/edn-text)
            (and (str/starts-with? t "{") (prose-map-start? t 0) (extend-form lines i c0 :medn)
                 (let [[text e] (extend-form lines i c0 :medn)]
                   (str/blank? (first (split-comment (subs text e))))))
            (let [[text e j] (extend-form lines i c0 :medn)
                  pos (text-pos text [i c0])
                  res (try (let [[v role] (read-medn text 0 pos)]
                             (if (= role :prop) {:map v} {:error "not a map"}))
                           (catch Exception ex {:error (error-message ex)}))
                  note (second (split-comment (subs text e)))]
              (recur (inc j)
                     (cond-> (conj out (if (:map res)
                                         (assoc rec :kind :map :map (:map res) :last j)
                                         (assoc rec :kind :error :message (:error res) :source (subs text 0 e) :last j)))
                       note (conj (assoc rec :kind :comment :text note :line j)))))

            ;; a bracketed form: an opener, a block alone, or a block in prose
            (re-find #"^\[\s*:" t)
            (if-let [[text e j] (extend-form lines i c0 :medn)]
              (let [[trail note] (split-comment (subs text e))
                    pos  (text-pos text [i c0])
                    read (try {:v (first (read-medn text 0 pos))}
                              (catch clojure.lang.ExceptionInfo ex {:error (error-message ex) :at (::at (ex-data ex))})
                              (catch Exception ex {:error (error-message ex)}))]
                (cond
                  (:error read)
                  (recur (inc j) (conj out (assoc rec :kind :error :message (:error read) :source (subs text 0 e)
                                                  :at (pos (or (:at read) 0)) :last j)))
                  (str/blank? trail)
                  (let [form (:v read)
                        opener? (and (block? form) (empty? (kids-of form)))]
                    (recur (inc j) (conj out (assoc rec :kind (if opener? :opener :form) :form form
                                                    :comment note :last j))))
                  (and (block? (:v read)) (empty? (kids-of (:v read))) (= i j))
                  (recur (inc j) (conj out (assoc rec :kind :opener :form (:v read) :comment note
                                                  :text (str/trim trail)
                                                  :text-col (+ c0 e (- (count trail) (count (str/triml trail))))
                                                  :last j)))
                  ;; a complete block followed by text is a block in prose (@parser/opener-body)
                  :else
                  (let [[pt pnote] (split-comment t)]
                    (recur (inc i) (conj out (assoc rec :kind :prose :text pt :comment pnote))))))
              (recur (inc i) (conj out (assoc rec :kind :error :message "unclosed bracket" :source t))))

            (re-matches #"([-*]|\d+\.)\s+.*" t)
            (let [[_ marker num body] (re-matches #"([-*]|(\d+)\.)\s+(.*)" t)
                  [body note] (split-comment body)
                  [_ box after] (re-matches #"\[([ xX])\](?:\s+(.*)|$)" body)
                  text (if box (or after "") body)
                  lead (count (re-find #"^(?:[-*]|\d+\.)\s+" t))]
              (recur (inc i) (conj out (assoc rec :kind :item :ordered (some? num)
                                              :start (some-> num parse-long)
                                              :status (when box (if (= box " ") :open :closed))
                                              :text text
                                              :text-col (+ c0 lead (if box (- (count body) (count text)) 0))
                                              :comment note))))

            (let [[tt] (split-comment t)] (and (str/starts-with? tt "|") (str/ends-with? tt "|") (> (count tt) 1)))
            (let [[tt note] (split-comment t)
                  cells (row-cells tt)]
              (recur (inc i) (conj out (assoc rec :kind :row :cells cells :comment note
                                              :sep (every? #(re-matches #"\s*:?-+:?\s*" (second %)) cells)))))

            (re-matches #">(?:\s.*)?" t)
            (recur (inc i) (conj out (assoc rec :kind :quote
                                            :text (if (> (count t) 1) (subs t 2) "")
                                            :text-col (+ c0 2))))

            :else
            (let [[pt note] (split-comment t)]
              (recur (inc i) (conj out (assoc rec :kind :prose :text pt :comment note))))))))))

;; ---------------------------------------------------------------------------
;; the structure pass
;; ---------------------------------------------------------------------------

(defn- nest
  "Nest records by indentation (@parser/nest-parent): each takes the records
  below it with more indentation as `:kids`; `:gap` marks a blank line before."
  [recs]
  (let [recs (vec (second (reduce (fn [[gap acc] r]
                                    (if (= :blank (:kind r))
                                      [true acc]
                                      [false (conj acc (assoc r :gap gap))]))
                                  [false []] recs)))
        n    (count recs)]
    (letfn [(level [i parent-indent]
              (loop [i i, out []]
                (if (and (< i n) (> (:indent (nth recs i)) parent-indent))
                  (let [r (nth recs i)
                        [kids j] (level (inc i) (:indent r))]
                    (recur j (conj out (assoc r :kids kids))))
                  [out i])))]
      (first (level 0 -1)))))

(defn- sectionize
  "A heading of `n` `#` characters, `n` ≥ 2, takes the siblings after it up to
  the next heading of `n` or fewer (@parser/heading)."
  [nodes]
  (loop [nodes (seq nodes), out []]
    (if-let [nd (first nodes)]
      (if (and (= :heading (:kind nd)) (>= (:level nd) 2))
        (let [stop? (fn [x] (and (= :heading (:kind x)) (<= (:level x) (:level nd))))
              [taken more] (split-with (complement stop?) (rest nodes))]
          (recur more (conj out (assoc nd :kids (sectionize (concat (:kids nd) taken))))))
        (recur (rest nodes) (conj out (update nd :kids sectionize))))
      out)))

;; ---------------------------------------------------------------------------
;; the block pass
;; ---------------------------------------------------------------------------

(def ^:private ^:dynamic *doc*
  "An atom of what `#` lines give the `:doc` block: `:attrs`, its attribute maps
  [[map pos] …] in order, and `:heads`, the heads they give it."
  nil)

(def ^:private ^:dynamic *map-pos*
  "[line col] in a quote's text → [line col] in the source."
  identity)

(defn- at [line col] (*map-pos* [line col]))

(defn- line-pos [rec text-col] (fn [i] (at (:line rec) (+ text-col i))))

(def ^:private join-tag {:prose :p :item :list :quote :quote :row :table})

(declare build-kids parse-lines)

(defn- head-block
  "What a line's text gives the block it opens, when the text is its head
  (@parser/line-marker): the block's attributes with the maps written in the
  text merged (@parser/attrs-enclosing), and its first children — the `[:h …]`
  head, holding the line's comment at its position (@parser/comment-place), or
  the comment alone when the line has no text."
  [attrs rec]
  (let [pos   (line-pos rec (:text-col rec))
        {:keys [kids] :as res} (if (seq (:text rec))
                                 (inline (:text rec) pos)
                                 {:kids [] :attrs []})
        attrs (reduce (fn [a [m p]] (merge-into a m p)) attrs (:attrs res))
        note  (when (:comment rec) [:comment (:comment rec)])]
    [attrs (cond (seq kids) [(with-meta (into [:h] (cond-> kids note (conj note)))
                               {::range [(pos 0) (pos (count (:text rec)))]})]
                 note       [note]
                 :else      [])]))

(defn- finish
  "A block with the kids and parent-attrs that `build-kids` returned for it."
  [tag attrs lead {:keys [kids attrs-in]}]
  (make-block tag (reduce (fn [a [m p]] (merge-into a m p)) attrs attrs-in) (concat lead kids)))

(defn- item-block [rec]
  (let [res   (inline (:text rec) (line-pos rec (:text-col rec)))
        attrs (cond-> {} (:status rec) (assoc :status (:status rec)))
        attrs (reduce (fn [a [m p]] (merge-into a m p)) attrs (:attrs res))
        kids  (cond-> (:kids res) (:comment rec) (conj [:comment (:comment rec)]))]
    (finish :item attrs kids (build-kids (:kids rec) {:tag :item}))))

(defn- row-block [rec]
  (let [cells (for [[k text] (:cells rec)]
                (let [res (inline (str/trim text)
                                  (line-pos rec (+ (:col rec) k (- (count text) (count (str/triml text))))))]
                  (make-block :cell (reduce (fn [a [m p]] (merge-into a m p)) {} (:attrs res)) (:kids res))))]
    (finish :row {} (cond-> (vec cells) (:comment rec) (conj [:comment (:comment rec)]))
            (build-kids (:kids rec) {:tag :row}))))

(defn- prose-joined
  "The text of a run of prose lines, joined with a space, comments as markers:
  [text pos comments]."
  [segs]
  (loop [segs segs, sb (StringBuilder.), spans [], comments []]
    (if-let [{:keys [text rec comment]} (first segs)]
      (if comment
        (do (.append sb (str "\u0001" (count comments) "\u0002"))
            (recur (rest segs) sb spans (conj comments comment)))
        (do (when (pos? (.length sb)) (.append sb " "))
            (let [start (.length sb)]
              (.append sb ^String text)
              (recur (rest segs) sb (conj spans [start rec]) comments))))
      [(.toString sb)
       (fn [i]
         (if-let [[start rec] (last (filter #(<= (first %) i) spans))]
           (at (:line rec) (+ (:col rec) (- i start)))
           (at 0 0)))
       comments])))

(defn- close-group
  "Realize the open join `g`: its block, or, when it joins into its parent
  (@parser/join-parent), its content and the attributes it gives the parent."
  [g]
  (case (:type g)
    :prose (let [[text pos comments] (prose-joined (:segs g))
                 res   (inline text pos comments)
                 attrs (concat (:attrs res) (:attached g))]
             (if (:into g)
               {:kids (:kids res) :attrs-in attrs}
               {:kids [(make-block :p (reduce (fn [a [m p]] (merge-into a m p)) {} attrs)
                                   (concat (:kids res) (:after g)))]}))
    :item  (let [given (cond-> [] (:ordered g) (conj [(cond-> {:ordered true} (not= 1 (:start g 1)) (assoc :start (:start g)))
                                                      (:pos g)]))
                 attrs (concat given (:attached g))]
             (if (:into g)
               {:kids (:items g) :attrs-in attrs}
               {:kids [(make-block :list (reduce (fn [a [m p]] (merge-into a m p)) {} attrs) (:items g))]}))
    :quote (let [qlines (:lines g)
                 body   (str/join "\n" (map :text qlines))
                 res    (binding [*map-pos* (let [outer *map-pos*]
                                              (fn [[l c]] (let [{:keys [line col]} (nth qlines (min l (dec (count qlines))))]
                                                            (outer [line (+ col c)]))))]
                          (parse-lines (str/split-lines body) :quote))
                 attrs  (concat (:attrs-in res) (:attached g))]
             (if (:into g)
               {:kids (concat (:kids res) (:after g)) :attrs-in attrs}
               {:kids [(make-block :quote (reduce (fn [a [m p]] (merge-into a m p)) {} attrs)
                                   (concat (:kids res) (:after g)))]}))
    :row   (if (:into g)
             {:kids (:rows g) :attrs-in (:attached g)}
             {:kids [(make-block :table (reduce (fn [a [m p]] (merge-into a m p)) {} (:attached g)) (:rows g))]})))

(defn- leaf?
  "A comment never becomes a `:code-block`'s child (@parser/attached)."
  [b]
  (= :code-block (first b)))

(defn- add-to-last
  "Add an attached map or comment to the block `b` (@parser/attached)."
  [b {:keys [kind map text] :as nd}]
  (if (= kind :map)
    (merge-block b map (at (:line nd) (:col nd)))
    (conj b [:comment text])))

(defn- attach-to-group
  "Add an attached line to the block the open join `g` makes (@parser/attached):
  a map to its attributes, a comment as its child at the comment's position."
  [g nd]
  (if (= :map (:kind nd))
    (update g :attached conj [(:map nd) (at (:line nd) (:col nd))])
    (let [c [:comment (:text nd)]]
      (case (:type g)
        :prose (update g :segs conj {:comment (:text nd)})
        ;; a comment line is read with the quote's text, so it lands where that
        ;; reading puts it (escalated: @parser/attached against @parser/join-break)
        :quote (update g :lines conj {:text (str ";; " (:text nd)) :line (:line nd) :col (:col nd)})
        :item  (update g :items conj c)
        :row   (update g :rows conj c)))))

(defn- mark-header
  "The row before a separator row carries `:header true` (@parser/table-rows)."
  [rows]
  (if-let [k (last (keep-indexed (fn [k r] (when (= :row (first r)) k)) rows))]
    (update rows k merge-block {:header true} nil)
    rows))


(defn- last-line
  "The last line a node and the nodes nested in it were read from."
  [nd]
  (reduce max (or (:last nd) (:line nd)) (map last-line (:kids nd))))

(defn- node-range
  "The source range a block line and its nested lines were read from."
  [nd]
  (let [[l] (at (last-line nd) 0)]
    [(at (:line nd) (:col nd)) [l (count (nth *src-lines* l ""))]]))

(defn- block-of
  "The block a block line makes, with its kids: [block] or more."
  [nd]
  (case (:kind nd)
    :heading (let [[attrs lead] (head-block {} nd)]
               [(vary-meta (finish :sec attrs lead (build-kids (:kids nd) {:tag :sec}))
                           assoc ::heading {:line (first (at (:line nd) 0)) :level (:level nd)})])
    :opener  (let [form  (:form nd)
                   nm    (name (first form))
                   hide? (and (str/ends-with? nm "-") (> (count nm) 1) (nil? (namespace (first form))))
                   tag   (if hide? (keyword (subs nm 0 (dec (count nm)))) (first form))
                   attrs (cond-> (attrs-of form) hide? (merge-into {:hidden true} nil))
                   [attrs lead] (head-block attrs nd)]
               [(vary-meta (finish tag attrs lead (build-kids (:kids nd) {:tag tag :block-line true}))
                           assoc ::range (node-range nd))])
    :form    (let [form (cond-> (:form nd) (:comment nd) (conj [:comment (:comment nd)]))]
               [(vary-meta (finish (first form) (attrs-of form) (kids-of form)
                                   (build-kids (:kids nd) {:tag (first form) :block-line true}))
                           #(merge (meta form) % {::range (node-range nd)}))])
    :fence   (let [attrs (cond-> {} (:lang nd) (assoc :lang (:lang nd)))
                   attrs (if-let [info (:info nd)]
                           (try (let [[v role] (read-medn info 0 (fn [i] (at (:line nd) (+ (:info-col nd) i))))]
                                  (if (= role :prop) (merge-into attrs v (at (:line nd) (:info-col nd))) attrs))
                                (catch Exception ex (diag! (at (:line nd) (:info-col nd)) (error-message ex)) attrs))
                           attrs)]
               (into [(make-block :code-block attrs [(:body nd)])] (:kids (build-kids (:kids nd) {:tag :doc}))))
    :error   (into [(error-block (or (:at nd) (at (:line nd) (:col nd))) (:message nd) (:source nd))]
                   (:kids (build-kids (:kids nd) {:tag :doc})))))

(defn- build-kids
  "The blocks of sibling nodes under a parent `{:tag t :block-line b}`:
  {:kids [...] :attrs-in [[map pos] …]}, the attrs going to the parent."
  [nodes {:keys [tag block-line]}]
  (loop [nodes (seq nodes), out [], g nil, prev nil, attrs-in []]
    (let [close (fn [out g]
                  (if g
                    (let [{:keys [kids] :as r} (close-group g)]
                      [(into out kids) (:attrs-in r)])
                    [out nil]))]
      (if-let [nd (first nodes)]
        (let [gap  (:gap nd)
              kind (:kind nd)
              [out g prev attrs-in] (if (and gap g)
                                      (let [[out a] (close out g)] [out nil nil (into attrs-in a)])
                                      [out g (if gap nil prev) attrs-in])]
          (case kind
            (:comment :map)
            (let [p (at (:line nd) (:col nd))
                  [out g attrs-in]
                  (cond
                    (= prev :group) [out (attach-to-group g nd) attrs-in]
                    (= prev :doc)   (if (= kind :map)
                                      (do (swap! *doc* update :attrs conj [(:map nd) p]) [out g attrs-in])
                                      [(conj out [:comment (:text nd)]) g attrs-in])
                    (and (= prev :block) (seq out) (vector? (peek out))
                         (or (= kind :map) (not (leaf? (peek out)))))
                    [(conj (pop out) (add-to-last (peek out) nd)) g attrs-in]
                    (= kind :map) [out g (conj attrs-in [(:map nd) p])]
                    :else [(conj out [:comment (:text nd)]) g attrs-in])
                  more (:kids (build-kids (:kids nd) {:tag tag}))]
              (recur (next nodes) (into out more) g prev attrs-in))

            (:prose :item :quote :row)
            (let [jt     (join-tag kind)
                  same?  (and g (= (:type g) kind) (or (not= kind :item) (= (:ordered g) (:ordered nd))))
                  [out g attrs-in] (if (and g (not same?))
                                     (let [[out a] (close out g)] [out nil (into attrs-in a)])
                                     [out g attrs-in])
                  into?  (and block-line (= tag jt))
                  g      (or g (cond-> {:type kind :into into? :attached [] :pos (at (:line nd) (:col nd))}
                                 (= kind :prose) (assoc :segs [] :after [])
                                 (= kind :item)  (assoc :items [] :ordered (:ordered nd) :start (:start nd))
                                 (= kind :quote) (assoc :lines [] :after [])
                                 (= kind :row)   (assoc :rows [])))
                  kids   (:kids nd)]
              (case kind
                :prose (let [g (update g :segs conj {:text (:text nd) :rec (assoc nd :col (:col nd))})
                             g (cond-> g (:comment nd) (update :segs conj {:comment (:comment nd)}))]
                         (if (seq kids)
                           ;; a child of the joined block ends the join (@parser/join-break)
                           (let [r (build-kids kids {:tag :p})
                                 g (-> g (update :after into (:kids r)) (update :attached into (:attrs-in r)))
                                 [out a] (close out g)]
                             (recur (next nodes) out nil (if (:into g) prev :block) (into attrs-in a)))
                           (recur (next nodes) out g :group attrs-in)))
                :quote (let [g (update g :lines conj {:text (:text nd) :line (:line nd) :col (:text-col nd)})]
                         (if (seq kids)
                           (let [r (build-kids kids {:tag :quote})
                                 g (-> g (update :after into (:kids r)) (update :attached into (:attrs-in r)))
                                 [out a] (close out g)]
                             (recur (next nodes) out nil :block (into attrs-in a)))
                           (recur (next nodes) out g :group attrs-in)))
                :item  (recur (next nodes) out (update g :items conj (item-block nd)) :group attrs-in)
                :row   (if (:sep nd)
                         (recur (next nodes) out (update g :rows mark-header) :group attrs-in)
                         (recur (next nodes) out (update g :rows conj (row-block nd)) :group attrs-in))))

            (let [[out a] (close out g)
                  attrs-in (into attrs-in a)]
              (if (and (= kind :heading) (= 1 (:level nd)))
                ;; `#` opens the document, wherever it stands (@parser/heading);
                ;; its head goes first (@parser/line-marker)
                (let [[attrs lead] (head-block {} nd)
                      [heads lead] (if (= :h (ffirst lead)) [lead []] [[] lead])]
                  (swap! *doc* #(-> % (update :attrs conj [attrs (at (:line nd) (:col nd))])
                                    (update :heads into heads)
                                    (update :h1 conj (first (at (:line nd) 0)))))
                  (recur (next nodes) (into (into out lead) (:kids (build-kids (:kids nd) {:tag :doc})))
                         nil :doc attrs-in))
                (recur (next nodes) (into out (block-of nd)) nil :block attrs-in)))))
        (let [[out a] (close out g)]
          {:kids out :attrs-in (into attrs-in a)})))))

(defn- parse-lines
  "Kids and parent attributes of a run of lines read as medl."
  [lines tag]
  (build-kids (sectionize (nest (classify (vec lines)))) {:tag tag}))

;; ---------------------------------------------------------------------------
;; entry points
;; ---------------------------------------------------------------------------

(defn- edn-file
  "A file whose content is one `[:doc …]` form compiles to it (@parser/edn-file)."
  [src]
  (let [t (str/trim src)]
    (when (and (re-find #"^\[:doc[\s\]{]" t) (= (count t) (balanced-end t 0)))
      (try (let [[v] (read-medn t 0 (text-pos t [0 0]))] (when (block? v) v))
           (catch Exception _ nil)))))

(defn- head? [x] (and (block? x) (= :h (first x))))

(defn- valid-id
  "The `:id` of a block at the given place, or nil when the @tree forbids it
  there (@tree/doc-identity, @tree/id-keyword, @tree/id-unique)."
  [tag id seen]
  (cond (= :doc tag) "the document's identity is its name"
        (not (and (keyword? id) (nil? (namespace id)))) "an :id is a keyword without a namespace"
        (contains? seen id) "another block already has this :id"
        :else nil))

(defn- plain?
  "Does `v` print as EDN that reads back as itself (@tree/tree-plain)?"
  [v]
  (= v (try (edn/read-string {:default tagged-literal} (pr-str v)) (catch Exception _ ::unreadable))))

(defn- plain-attrs
  "`attrs` without the attributes whose value does not read back as itself,
  each reported (@parser/parse-valid): a fence's language that is no keyword."
  [attrs]
  (reduce-kv (fn [a k v]
               (if (and (plain? k) (plain? v))
                 a
                 (do (diag! [0 0] (str "attribute " (pr-str k) " does not read back as EDN; dropped"))
                     (dissoc a k))))
             attrs attrs))

(defn- validate
  "Make the parser's output satisfy @tree before anything else
  (@parser/parse-valid): an attribute that breaks a requirement is dropped,
  the one written last first; a block that breaks one with no attribute to
  blame becomes an `:error` block — a reference with no target, and every head
  after a block's first (@tree/head-one). An attribute that would not read
  back as itself is dropped too, and a child that would not becomes an `:error`
  block (@tree/tree-plain), so a reference whose only target does not read back
  is left with none. Blocks are visited in document order,
  so of two equal ids the later is dropped."
  [tree]
  (let [seen (volatile! #{})]
    (letfn [(walk [b]
              (let [tag   (first b)
                    attrs (plain-attrs (attrs-of b))
                    id    (:id attrs)
                    why   (when (contains? attrs :id) (valid-id tag id @seen))
                    attrs (if why
                            (do (diag! [0 0] (str why "; :id " (pr-str id) " dropped")) (dissoc attrs :id))
                            (do (when (contains? attrs :id) (vswap! seen conj id)) attrs))
                    kids  (loop [ks (seq (kids-of b)), out [], head false]
                            (if ks
                              (let [k (first ks)]
                               (cond
                                (and (not (block? k)) (not (plain? k)))
                                (recur (next ks) (conj out (error-block [0 0] "this does not read back as EDN; not kept" (pr-str k))) head)
                                (not (block? k)) (recur (next ks) (conj out k) head)
                                (and (head? k) head)
                                (recur (next ks) (conj out (error-block [0 0] "a block has one head; this one is not kept" (pr-str k))) head)
                                :else (recur (next ks) (conj out (walk k)) (or head (head? k)))))
                              out))]
                (if (and (= :ref tag) (not-any? keyword? kids))
                  (error-block [0 0] "a reference needs a target keyword" (pr-str b))
                  (let [b' (make-block tag attrs kids)]
                    (with-meta b' (cond-> (merge (meta b) (meta b'))
                                    (not (contains? attrs :id)) (dissoc ::id-range)))))))]
      (let [t (walk tree)]
        (if (map? (second t)) t (into [:doc {}] (rest t)))))))

(defn parse*
  "Compile `src` to {:tree t :diagnostics [{:line :col :severity :message} …]
  :glued [{:line :col :name} …] :titles [line …]}: beside the diagnostics, the
  glued `@name`s (@parser/ref-glued-report) and the lines of the `#` headings.
  The tree's blocks carry where they were read from as metadata (`::range`,
  `::targets`, `::id-range`, `::heading`); positions count from 0."
  [src]
  (binding [*diags* (atom [])
            *glued* (atom [])
            *src-lines* (vec (str/split-lines src))
            *doc*   (atom {:attrs [] :heads [] :h1 []})]
    (let [tree (or (edn-file src)
                   (let [{:keys [kids attrs-in]} (parse-lines (str/split-lines src) :doc)
                         attrs (reduce (fn [a [m p]] (merge-into a m p)) {}
                                       (concat attrs-in (:attrs @*doc*)))]
                     (make-block :doc attrs (concat (:heads @*doc*) kids))))]
      {:tree (validate tree) :diagnostics @*diags*
       :glued (vec (distinct @*glued*)) :titles (:h1 @*doc*)})))

(defn parse
  "Compile a medl string into its tree."
  [src]
  (:tree (parse* src)))

(defn diagnostics
  "The diagnostics the parser reports for `src`."
  [src]
  (:diagnostics (parse* src)))

(defn read-map
  "The map a `{…}` string reads as in medn, or nil when it does not read as one."
  [s]
  (try (let [s (str/trim s)
             [v role e] (read-medn s 0 (text-pos s [0 0]))]
         (when (and (= role :prop) (= e (count s))) v))
       (catch Exception _ nil)))

(defn frontmatter
  "The map on the document's first line, or {} (@parser/attached)."
  [src]
  (let [lines (str/split-lines src)
        l     (first (remove #(or (str/blank? %) (str/starts-with? (str/triml %) ";;")) lines))]
    (or (when (and l (str/starts-with? (str/triml l) "{"))
          (let [i (.indexOf ^java.util.List (vec lines) l)
                [text e] (extend-form (vec lines) i (second (indent-of l)) :medn)]
            (when e (read-map (subs text 0 e)))))
        {})))

(defn normalize
  "Merge adjacent string children throughout the tree, for content comparison."
  [x]
  (if (and (vector? x) (keyword? (first x)))
    (let [parts  (map normalize (rest x))
          merged (reduce (fn [acc p]
                           (if (and (string? p) (string? (peek acc)))
                             (conj (pop acc) (str (peek acc) p))
                             (conj acc p)))
                         [] parts)]
      (into [(first x)] merged))
    x))

(defn -main [& [in]]
  (println (pr-str (parse (slurp (or in "spec/parser.medl"))))))
