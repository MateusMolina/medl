;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.parser
  "Compile medl text into its document (spec: @parser, @block).

  Three passes. The line pass classifies every line (@parser/concepts): a fence,
  a heading, an opener (a bracket that is a block at the start of a line, with
  any brackets glued to it), an item, or a prose line; a fence, and a line read
  as one with the lines its brackets close on (@parser/bracket-lines), are one
  record. The structure pass nests records by indentation
  (@parser/nest-parent) and groups headings into sections. The block pass joins
  continued lines (@parser/continue) and adjacent sibling lines (@parser/join),
  makes a line's text its block's head or content (@parser/line-marker) and
  reads text in its environment: prose for running text, and medn inside
  brackets.

  A block is `[tag & children]`: ids, flags and properties are children
  (`[:id :x]`, `[:wide]`, `[:src \"x\"]`), in the order written.

  `parse` returns the document; `parse*` returns {:tree :unclosed},
  each unclosed delimiter {:line :col :delimiter}, 0-based like LSP positions;
  a `[` that would begin a bracket had it a `]` counts as one
  (escalations/esc-unbalanced-bracket-well-formed.medl)."
  (:require #?(:clj [clojure.edn :as edn] :cljs [cljs.reader :as edn])
            [clojure.string :as str])
  #?(:cljs (:import [goog.string StringBuffer])))

;; ---------------------------------------------------------------------------
;; positions
;; ---------------------------------------------------------------------------

(def ^:private ^:dynamic *unclosed* nil)

(def ^:private ^:dynamic *src-lines* [])

;; Where a block was read from rides on the document as metadata, which leaves
;; its value unchanged: `::range` [[line col] [line col]], its
;; @parser/source-range, on every block, and on an `[:id k]` child (the token
;; that names it: `::k`, or `:k` of `[:id :k]`); a reference's `::targets`, the
;; range of its target; and `::block-range` on `[:id k]`, the run that writes
;; the block itself (`::k`, `[::k …]` or `[:id :k …]`).

(defn- text-pos
  "index → [line col] for a text that starts at [line col] and may span lines."
  [s [line col]]
  (fn [i]
    (let [i (min i (count s))]
      (loop [j 0, l line, c col]
        (cond (>= j i) [l c]
              (= \newline (nth s j)) (recur (inc j) (inc l) 0)
              :else (recur (inc j) l (inc c)))))))

(defn- shift-pos [pos k] (fn [i] (pos (+ i k))))

(defn- error-block
  "A part the parser cannot read or make (@parser/parse-total): kept in place
  as its source, which it is the @parser/source-range of, from `pos`."
  [pos message source]
  (let [src (str/trim (str source))]
    ^{::range [pos ((text-pos src pos) (count src))]}
    [:error [:message message] src]))

(defn- unclosed!
  "Note an opening delimiter with no closing partner (@parser/delim-unclosed).
  It tells a well-formed text (@highlight/well-formed) from one that is not."
  [[line col] d]
  (when *unclosed* (swap! *unclosed* conj {:line line :col col :delimiter d})))

;; ---------------------------------------------------------------------------
;; lexical scanning
;; ---------------------------------------------------------------------------

;; The host's character classes. A character is a char on the JVM and a string
;; of one UTF-16 code unit in JavaScript; both answer as Java does.

(defn- code
  "The UTF-16 code of character `c`."
  [c]
  #?(:clj (int c) :cljs (.charCodeAt c 0)))

(defn whitespace?
  "Is character `c` whitespace as Java's Character/isWhitespace says?"
  [c]
  #?(:clj (Character/isWhitespace (char c))
     :cljs (boolean (and (re-matches #"[\s\u001C-\u001F]" c)
                         (not (#{"\u00A0" "\u2007" "\u202F" "\uFEFF"} c))))))

#?(:cljs (def ^:private letter-or-digit-re (js/RegExp. "^[\\p{L}\\p{Nd}]$" "u")))

(defn- letter-or-digit?
  "Is character `c` a letter or a digit as Java's Character/isLetterOrDigit
  says?"
  [c]
  #?(:clj (Character/isLetterOrDigit (char c))
     :cljs (.test letter-or-digit-re c)))

;; ---------------------------------------------------------------------------
;; names (@parser/edn-name)
;; ---------------------------------------------------------------------------

#?(:cljs (def ^:private digit-re (js/RegExp. "^\\p{Nd}$" "u")))

(defn- digit?
  "Is character `c` a digit as Java's Character/isDigit says?"
  [c]
  #?(:clj (Character/isDigit (char c))
     :cljs (.test digit-re c)))

(defn edn-name
  "The @parser/edn-name of `nm`, a name an author writes: a `_` before each
  digit that starts it or follows a `.` or a `/` in it."
  [^String nm]
  (apply str (map-indexed (fn [i c]
                            (if (and (digit? c) (or (zero? i) (#{\. \/} (nth nm (dec i)))))
                              (str "_" c)
                              c))
                          nm)))

(defn written-name
  "The name `n` as an author writes it: without the `_` that starts it when a
  digit follows that `_` (@lsp/lsp-written-name)."
  [^String n]
  (if (and (str/starts-with? n "_") (< 1 (count n)) (digit? (nth n 1)))
    (subs n 1)
    n))

(defn written-target
  "The spelling `t` of a target, `ns/a.b`, with each of its names written as
  `written-name` writes it."
  [t]
  (apply str (map written-name (re-seq #"[^./]+|[./]" t))))

;; Character/isWhitespace and String interop are slow under babashka's
;; interpreter, and these run for every character: ASCII is looked up.
(def ^:private ascii-ws
  "For each ASCII character, by its code, whether it separates tokens in EDN:
  Java's whitespace, and `,`."
  (mapv #(or (whitespace? (char %)) (= \, (char %))) (range 128)))

(defn- ws? [c]
  (if-some [w (get ascii-ws (code c))]
    w
    (whitespace? c)))

(def ^:private terminators #{\( \) \[ \] \{ \} \" \;})

(defn- token-end [^String s i]
  (let [n (count s)]
    (loop [j i]
      (if (and (< j n) (let [c (nth s j)] (not (or (ws? c) (terminators c)))))
        (recur (inc j))
        j))))

(defn- string-end
  "Index after the string literal opening at `i`, or nil when it never closes."
  [^String s i]
  (let [n (count s)]
    (loop [j (inc i)]
      (when (< j n)
        (case (nth s j)
          \\ (recur (+ j 2))
          \" (inc j)
          (recur (inc j)))))))

(defn- run-length [^String s i c]
  (loop [j i] (if (and (< j (count s)) (= c (nth s j))) (recur (inc j)) (- j i))))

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

(defn- token-start? [^String s i]
  (or (zero? i) (let [c (nth s (dec i))] (or (ws? c) (#{\( \[ \{} c)))))

(defn- char-at [^String s i] (when (and (>= i 0) (< i (count s))) (nth s i)))

(defn- ascii-punct? [c] (and c (re-matches #"[!-/:-@\[-`{-~]" (str c))))

(defn- math-close
  "Index of the `$` that closes a `$…$` span of prose opening at `i`: the first
  that is not part of an @parser/escape, read in pairs (@parser/math-escape)."
  [^String s i]
  (loop [k (inc i)]
    (when-let [c (char-at s k)]
      (cond (and (= c \\) (ascii-punct? (char-at s (inc k)))) (recur (+ k 2))
            (= c \$) k
            :else (recur (inc k))))))

(defn- skip-ws
  "Skip EDN whitespace and `;` line comments from `i`."
  [^String s i]
  (let [n (count s)]
    (loop [j i]
      (cond (>= j n) j
            (ws? (nth s j)) (recur (inc j))
            (= \; (nth s j)) (recur (or (str/index-of s "\n" j) n))
            :else j))))

(defn- read-edn [s]
  (edn/read-string {:default tagged-literal} s))

(defn- edn-value?
  "Does `v` print as EDN and read back as an equal value (@block/edn-value)?"
  [v]
  (= v (try (read-edn (pr-str v)) (catch #?(:clj Exception :cljs :default) _ ::unreadable))))

;; ---------------------------------------------------------------------------
;; references (@parser/refs)
;; ---------------------------------------------------------------------------

(def ^:private two-slashes
  "What a name with more than one `/` gives (@parser/ref-error,
  @parser/medn-unreadable): a name holds one at most, as an EDN keyword does."
  "a name holds at most one /")

(defn- slashes? [^String s] (when-let [k (str/index-of s "/")] (str/index-of s "/" (inc k))))

(def ^:private name-punct
  "The characters, besides letters and digits, a reference's name takes
  (@parser/ref-at)."
  #{\. \* \+ \! \- \_ \? \$ \% \& \= \< \> \: \# \/})

(defn- name-char? [c] (or (letter-or-digit? c) (contains? name-punct c)))

(def ^:private trailing-punct
  "The characters a trailing run of which stays text after a bare `@name`
  (@parser/ref-punctuation)."
  #{\. \: \! \? \_ \*})

(defn- ref-start?
  "Is the `@` at `i` a reference, not part of a word (an e-mail address)? An
  `@[` is read before this is asked (@parser/ref-glued). `glue` is where the
  block or the closing delimiter read last ends: a `_` there is no text, as no
  block ends in one."
  [^String s i glue]
  (or (zero? i)
      (let [p (nth s (dec i))]
        (if (= p \_)
          (= glue i)
          (not (or (letter-or-digit? p) (#{\/ \. \-} p)))))))

(defn- ref-block
  "`[:ref target]`, carrying where it was read from."
  [target rng trng]
  (with-meta [:ref target] {::range rng ::targets [trng]}))

(defn- bare-name-at
  "The @parser/bare-name starting at `start`: the run of `name-char?` characters
  less any trailing run of @parser/ref-punctuation, when it starts with a letter
  or a digit; else nil."
  [^String s start]
  (let [n (count s)
        e (loop [j start] (if (and (< j n) (name-char? (nth s j))) (recur (inc j)) j))
        e (loop [e e] (if (and (> e start) (contains? trailing-punct (nth s (dec e)))) (recur (dec e)) e))]
    (when (and (> e start) (letter-or-digit? (nth s start)))
      (subs s start e))))

(defn- bare-name
  "The @parser/bare-name of an `@` at `i`, or nil."
  [^String s i]
  (bare-name-at s (inc i)))

(defn- read-tag-keyword
  "If `:t` reads in EDN as a keyword (at most one `/`, reading back equal),
  return it; else nil."
  [^String t]
  (when (and (seq t) (not (slashes? t)))
    (try (let [k (read-edn (str ":" t))]
           (when (and (keyword? k) (= (str ":" t) (pr-str k)) (edn-value? k))
             k))
         (catch #?(:clj Exception :cljs :default) _ nil))))

(def ^:private scheme-re
  "A URI scheme and `://`, or `mailto:` (@parser/ref-url)."
  #"^(?:[A-Za-z][A-Za-z0-9+.-]*://|mailto:)")

(defn- read-ref-name
  "Read a reference name `nm` starting at `name-start` (its outer range starting
  at `rng-start`), handling `t::m` (@parser/ref-tag). Returns `{:node block}` or
  `{:error msg}`. `bare?` is true for `@name`, false for an item of `@[…]`."
  [^String nm rng-start name-start pos bare?]
  (let [end (+ name-start (count nm))]
    (if-let [idx (str/index-of nm "::")]
      (let [t-str   (subs nm 0 idx)
            m-str   (subs nm (+ idx 2))
            t-kw    (read-tag-keyword t-str)
            m-start (+ name-start idx 2)]
        (cond
          (nil? t-kw)
          {:error "the target does not read back as EDN"}
          (or (str/includes? m-str "::")
              (empty? m-str)
              (not (letter-or-digit? (nth m-str 0)))
              (not (every? name-char? m-str))
              (and (not bare?) (re-find scheme-re m-str)))
          {:error "the target does not read back as EDN"}
          (slashes? m-str)
          {:error two-slashes}
          :else
          (let [m-kw (keyword (edn-name m-str))]
            (if (edn-value? m-kw)
              (let [tag-blk (with-meta [:tag t-kw] {::range [(pos name-start) (pos m-start)]})]
                {:node (with-meta [:ref m-kw tag-blk]
                         {::range [(pos rng-start) (pos end)]
                          ::targets [[(pos m-start) (pos end)]]})})
              {:error "the target does not read back as EDN"}))))
      (cond
        (not (and (seq nm) (letter-or-digit? (nth nm 0)) (every? name-char? nm)))
        {:error (str "@[…] holds " nm ", neither a name nor a URL")}
        (slashes? nm)
        {:error two-slashes}
        :else
        (let [t (keyword (edn-name nm))]
          (if (edn-value? t)
            {:node (ref-block t [(pos rng-start) (pos end)] [(pos rng-start) (pos end)])}
            {:error "the target does not read back as EDN"}))))))

(defn- read-bare-ref
  "`@name` at `i` → [ref end], or nil (@parser/ref-at, @parser/ref-tag). A name
  that neither reads is an error block (@parser/ref-error)."
  [^String s i pos]
  (when-let [nm (bare-name s i)]
    (let [e (+ i 1 (count nm))
          {:keys [node error]} (read-ref-name nm i (inc i) pos true)]
      [(if error (error-block (pos i) error (subs s i e)) node) e])))

(defn- id-start?
  "Is the `::` at `i` in prose an id, not part of a word (@parser/id-glued)?
  `glue` as in `ref-start?`."
  [^String s i glue]
  (or (zero? i)
      (let [p (nth s (dec i))]
        (if (= p \_)
          (= glue i)
          (not (or (letter-or-digit? p) (#{\/ \. \- \:} p)))))))

(defn- bare-id-name
  "The @parser/bare-name of a `::` at `i`, or nil."
  [^String s i]
  (when (and (= \: (char-at s i)) (= \: (char-at s (inc i))))
    (bare-name-at s (+ i 2))))

(defn- id-end
  "Index after the `::name` at `i` in prose, or nil when it writes none."
  [^String s i glue]
  (when (id-start? s i glue)
    (when-let [nm (bare-id-name s i)]
      (+ i 2 (count nm)))))

(defn- read-bare-id
  "`::name` at `i` → [id-or-error-block end], or nil (@parser/id-at,
  @parser/id-error)."
  [^String s i pos]
  (when-let [nm (bare-id-name s i)]
    (let [e (+ i 2 (count nm))]
      (if (str/includes? nm "/")
        [(error-block (pos i) "an id holds no /" (subs s i e)) e]
        (let [n (edn-name nm)
              k (try (let [k (read-edn (str ":" n))]
                       (when (and (keyword? k) (nil? (namespace k)) (= n (name k)) (edn-value? k))
                         k))
                     (catch #?(:clj Exception :cljs :default) _ nil))]
          (if k
            [(with-meta [:id k] {::range [(pos i) (pos e)] ::block-range [(pos i) (pos e)]}) e]
            [(error-block (pos i) "the id does not read back as EDN" (subs s i e)) e]))))))

(defn reads-id?
  "Does `text`, `::name` of @parser/id-at, produce `[:id target]` and nothing
  else?"
  [^String text target]
  (when (str/starts-with? text "::")
    (when-let [[node e] (read-bare-id text 0 (constantly [0 0]))]
      (and (= e (count text)) (= [:id target] node)))))

(defn- link-block
  "`[:link [:href u]]`, carrying where it was read from."
  [u rng]
  (with-meta [:link [:href u]] {::range rng}))

(defn- ref-bracket-end
  "Index after the `]` that balances the `[` of `@[…]` at `i`, honouring
  escapes (@parser/partner-escaped, @parser/partner-refs); nil when it never
  closes."
  [^String s i]
  (let [n (count s)]
    (loop [j (inc i), depth 1]
      (when (< j n)
        (let [c (nth s j)]
          (cond
            (and (= c \\) (ascii-punct? (char-at s (inc j)))) (recur (+ j 2) depth)
            (= c \[) (recur (inc j) (inc depth))
            (= c \]) (if (= depth 1) (inc j) (recur (inc j) (dec depth)))
            :else (recur (inc j) depth)))))))

(defn- ref-end
  "Index after the reference an `@` at `i` writes, as `inline` reads it but
  without making it; nil when it writes none. `glue` as in `ref-start?`."
  [^String s i glue]
  (cond
    (= \[ (char-at s (inc i))) (ref-bracket-end s (inc i))
    (not (ref-start? s i glue)) nil
    :else (when-let [nm (bare-name s i)] (+ i 1 (count nm)))))

(defn- read-ref-bracket
  "`@[…]` at `i` (@parser/ref-bracket): [node end]. One item gives the
  reference or the link itself, more a `:refs` group. Throws ex-info on what
  @parser/ref-error makes an error block."
  [^String s i pos]
  (let [n (count s)
        item-end (fn [k] (loop [k k] (if (and (< k n) (let [ch (nth s k)]
                                                        (not (or (whitespace? ch) (= \] ch)))))
                                         (recur (inc k)) k)))
        skip-sp  (fn [k] (loop [k k] (if (and (< k n) (whitespace? (nth s k))) (recur (inc k)) k)))]
    (loop [j (skip-sp (+ i 2)), items []]
      (when (>= j n) (throw (ex-info "unclosed @[" {})))
      (if (= \] (nth s j))
        (let [e (inc j)
              node (cond (empty? items) (throw (ex-info "@[…] holds no item" {}))
                         (= 1 (count items)) (first items)
                         (some #(= :link (first %)) items) (throw (ex-info "a URL stands beside another item in @[…]" {}))
                         :else (into [:refs] items))]
          [(with-meta node (assoc (meta node) ::range [(pos i) (pos e)])) e])
        (let [te   (item-end j)
              item (subs s j te)
              _    (when (empty? item) (throw (ex-info (str "unexpected " (nth s j) " in @[…]") {})))
              node (if (re-find scheme-re item)
                     (link-block item [(pos j) (pos te)])
                     (let [{:keys [node error]} (read-ref-name item j j pos false)]
                       (when error (throw (ex-info error {})))
                       node))]
          (recur (skip-sp te) (conj items node)))))))

(defn- read-ref-bracket-or-error
  "`@[…]` at `i`: [node end], an error block in its place when it cannot be
  read (@parser/ref-error); throws when it never closes."
  [^String s i pos]
  (let [e (or (ref-bracket-end s (inc i)) (throw (ex-info "unclosed @[" {})))]
    (try (read-ref-bracket s i pos)
         (catch #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) ex
           [(error-block (pos i) (or (ex-message ex) (str ex)) (subs s i e)) e]))))

(defn reads-ref?
  "Does `text`, `@name` of @parser/ref-at/@parser/ref-tag or `@[name]` of
  @parser/ref-bracket, produce a `:ref` block with target `target` and nothing
  else?"
  [^String text target]
  (let [bracket? (str/starts-with? text "@[")
        nm       (subs text (if bracket? 2 1) (- (count text) (if bracket? 1 0)))
        pos      (constantly [0 0])]
    (and (every? name-char? nm)
         (let [[node e] (if bracket?
                          (read-ref-bracket-or-error text 0 pos)
                          (read-bare-ref text 0 pos))]
           (and (= e (count text)) (= :ref (first node)) (= target (second node)))))))

;; ---------------------------------------------------------------------------
;; balanced spans and brackets (@parser/delimiters)
;; ---------------------------------------------------------------------------

(declare balanced-end prose-unit)

(defn- brace-span-end
  "Index after the `}` that balances the `{` of prose at `i`: the first `}`
  after it such that the characters between them, outside escapes, hold as
  many `{` as `}` and no run of them from their start holds more `}` than
  `{` (@parser/partner-braces); nil when unclosed."
  [^String s i]
  (let [n (count s)]
    (loop [j (inc i), depth 0]
      (when (< j n)
        (let [c (nth s j)]
          (cond (and (= c \\) (ascii-punct? (char-at s (inc j)))) (recur (+ j 2) depth)
                (= c \{) (recur (inc j) (inc depth))
                (= c \}) (if (zero? depth) (inc j) (recur (inc j) (dec depth)))
                :else (recur (inc j) depth)))))))

(defn- medn-prose-end
  "Index after the `}}` that closes a `{{…}}` prose span opening at `i` in
  medn: the first `}}` after it such that the characters between them,
  outside escapes, hold as many `{` as `}` and no run of them from their
  start holds more `}` than `{` (@parser/medn-prose, @parser/partner-braces);
  nil when unclosed."
  [^String s i]
  (let [n (count s)]
    (loop [j (+ i 2), depth 0]
      (when (< j n)
        (let [c (nth s j)]
          (cond (and (= c \\) (ascii-punct? (char-at s (inc j)))) (recur (+ j 2) depth)
                (= c \{) (recur (inc j) (inc depth))
                (= c \}) (cond (and (zero? depth) (= \} (char-at s (inc j)))) (+ j 2)
                              (zero? depth) nil
                              :else (recur (inc j) (dec depth)))
                :else (recur (inc j) depth)))))))

(defn- dec-pending
  "Consume one pending `#_` or `#tag` prefix on the top stack frame."
  [stack]
  (let [top (first stack)]
    (if (and top (pos? (:pending top)))
      (conj (rest stack) (update top :pending dec))
      stack)))

(defn- inc-pending [stack]
  (let [top (first stack)]
    (if top (conj (rest stack) (update top :pending inc)) stack)))

(defn- balanced-end
  "Index after the bracket that closes the `[`, `(` or `{` at `i` in medn,
  honouring strings, character literals, `;` comments, `{{…}}` prose spans
  directly in a vector or list, and `@` references (@parser/partner-escaped,
  @parser/partner-spans, @parser/partner-refs); nil when unclosed or
  mismatched."
  [^String s i]
  (let [n (count s)
        open-frame (fn [c] (case c \[ {:close \] :kind :vec :pending 0}
                                   \( {:close \) :kind :list :pending 0}
                                   \{ {:close \} :kind :map :pending 0}
                                   nil))]
    (when-let [f0 (open-frame (char-at s i))]
      (loop [j (inc i), stack (list f0)]
        (when (< j n)
          (let [c   (nth s j)
                top (first stack)]
            (cond
              (ws? c) (recur (inc j) stack)
              (= c \;) (recur (or (str/index-of s "\n" j) n) stack)
              (= c \") (when-let [e (string-end s j)] (recur e (dec-pending stack)))
              (= c \\) (recur (token-end s (min n (+ j 2))) (dec-pending stack))
              (= c \@)
              (cond
                (= \[ (char-at s (inc j)))
                (when-let [e (ref-bracket-end s (inc j))]
                  (recur e (dec-pending stack)))
                (token-start? s j)
                (if-let [e (ref-end s j -1)]
                  (recur e (dec-pending stack))
                  (recur (inc j) (dec-pending stack)))
                :else (recur (token-end s j) (dec-pending stack)))
              (= c \#)
              (let [d (char-at s (inc j))]
                (cond
                  (= d \{) (recur (+ j 2) (conj (dec-pending stack) {:close \} :kind :set :pending 0}))
                  (= d \_) (recur (+ j 2) (inc-pending stack))
                  (= d \#) (recur (token-end s (+ j 2)) (dec-pending stack))
                  :else (let [te (token-end s (inc j))]
                          (if (> te (inc j))
                            (recur te (inc-pending stack))
                            (recur (inc j) stack)))))
              (and (= c \{) (= \{ (char-at s (inc j)))
                   (#{:vec :list} (:kind top)) (zero? (:pending top)))
              (if-let [e (medn-prose-end s j)]
                (recur e stack)
                (recur (inc j) (conj (dec-pending stack) {:close \} :kind :map :pending 0})))
              (#{\( \[ \{} c)
              (recur (inc j) (conj (dec-pending stack) (open-frame c)))
              (#{\) \] \}} c)
              (cond (not= c (:close top)) nil
                    (= 1 (count stack)) (inc j)
                    :else (recur (inc j) (rest stack)))
              (= c \:)
              (if (= \: (char-at s (inc j)))
                (if-let [nm (bare-id-name s j)]
                  (recur (+ j 2 (count nm)) (dec-pending stack))
                  (recur (token-end s j) (dec-pending stack)))
                (let [te  (token-end s j)
                      tok (subs s j te)
                      k   (str/index-of tok "::")]
                  (if (and k (> k 1) (bare-id-name s (+ j k)))
                    (recur (+ j k) (dec-pending stack))
                    (recur te (dec-pending stack)))))
              :else
              (recur (token-end s j) (dec-pending stack)))))))))

;; ---------------------------------------------------------------------------
;; medn (@parser/medn-rules)
;; ---------------------------------------------------------------------------

(defn- block? [x] (and (vector? x) (keyword? (first x))))

(defn- slashed-name?
  "Is the token `t` a keyword or a symbol that holds more than one `/`
  (@parser/medn-unreadable)? Numbers and characters are neither."
  [^String t]
  (boolean (and (re-matches #":?[^0-9\\\"].*" t) (slashes? t))))

(declare read-item inline)

(defn- read-nested-text
  "Read the nested text of `s` from `start` to `end`, between the braces of a
  `{{…}}` span of @parser/medn-prose or of a `{…}` span @parser/glued to a
  block, in prose (@parser/medn-prose-lines, @parser/span-glued): vector of
  produced items."
  [^String s start end pos]
  (let [raw   (subs s start end)]
    (if-not (str/includes? raw "\n")
      (inline raw (shift-pos pos start))
      (let [parts (str/split raw #"\n" -1)
            k     (count parts)
            ;; start offset of each line part in `s`
            offs  (loop [ps parts, off start, acc []]
                    (if-let [p (first ps)]
                      (recur (rest ps) (+ off (count p) 1) (conj acc off))
                      acc))
            kept  (for [idx (range k)
                        :let [p (nth parts idx)]
                        :when (not (and (or (zero? idx) (= idx (dec k))) (str/blank? p)))
                        :let [p1   (if (< idx (dec k)) (str/trimr p) p)
                              lead (if (pos? idx) (- (count p1) (count (str/triml p1))) 0)
                              p2   (subs p1 lead)]]
                    [p2 (+ (nth offs idx) lead)])
            sb    #?(:clj (StringBuilder.) :cljs (StringBuffer.))
            spans (loop [ks kept, acc []]
                    (if-let [[p off] (first ks)]
                      (do (when (pos? (count acc)) (.append sb "\n"))
                          (let [at #?(:clj (.length sb) :cljs (.getLength sb))]
                            (.append sb p)
                            (recur (rest ks) (conj acc [at off]))))
                      acc))
            sub-pos (fn [idx]
                      (if-let [[at off] (last (filter #(<= (first %) idx) spans))]
                        (pos (+ off (- idx at)))
                        (pos start)))]
        (inline (.toString sb) sub-pos)))))

(defn- read-items
  "Read medn items from `i` up to `close`: [[{:v :at :src :splice?} …] end].
  When `allow-prose?` is true (vectors and lists), `{{…}}` enters prose and
  splices its items (@parser/medn-prose)."
  [^String s i close pos allow-prose?]
  (loop [j (skip-ws s i), items []]
    (cond
      (>= j (count s)) (throw (ex-info (str "unclosed, expected " close) {}))
      (= close (nth s j)) [items (inc j)]
      (and allow-prose? (= \{ (nth s j)) (= \{ (char-at s (inc j))))
      (if-let [e (medn-prose-end s j)]
        (let [vs (read-nested-text s (+ j 2) (- e 2) pos)]
          (recur (skip-ws s e) (into items (map (fn [v] {:v v :at j :src (subs s j e) :prose true}) vs))))
        (do (unclosed! (pos j) "{{")
            (let [[item e] (read-item s j pos)]
              (recur (skip-ws s e) (conj items (assoc item :at j :src (subs s j e)))))))
      :else
      (let [[item e] (read-item s j pos)]
        (recur (skip-ws s e)
               (if (= :discard (:role item))
                 items
                 (conj items (assoc item :at j :src (subs s j e)))))))))

(defn- keyword-first
  "The first item of the `[…]` at `i`, when it is written as a keyword (not
  `::name`): its token (up to any `::name` that ends it); else nil."
  [^String s i]
  (let [j (skip-ws s (inc i))
        k (char-at s (inc j))]
    (when (and (= \: (char-at s j)) k (not= \: k) (not (ws? k)) (not (terminators k)))
      (let [te  (token-end s j)
            tok (subs s j te)
            idx (str/index-of tok "::")]
        (if (and idx (> idx 1) (bare-id-name s (+ j idx)))
          (subs tok 0 idx)
          tok)))))

(defn- shorthand-first
  "When the first item of the `[…]` at `i` is written as an `@…` of @parser/refs
  or a `::name` of @parser/ids (@parser/medn-head), return `:ok` if it reads as
  a non-error block, `:error` if as an error block; else nil."
  [^String s i]
  (let [j (skip-ws s (inc i))
        c (char-at s j)]
    (cond
      (= c \@)
      (cond
        (= \[ (char-at s (inc j)))
        (when (ref-bracket-end s (inc j))
          (let [[node] (read-ref-bracket-or-error s j (constantly [0 0]))]
            (if (= :error (first node)) :error :ok)))
        :else
        (when-let [[node] (read-bare-ref s j (constantly [0 0]))]
          (if (= :error (first node)) :error :ok)))

      (and (= c \:) (= \: (char-at s (inc j))))
      (when-let [[node] (read-bare-id s j (constantly [0 0]))]
        (if (= :error (first node)) :error :ok))

      :else nil)))

(declare read-bracket-vec)

(defn- block-valued?
  "Does the medn item `item` play the role of a block (@roles): a `[…]` block,
  an `@…`, or a `::name`; an error block stands for the block it replaces, a
  `[…]` of @parser/medn-unreadable, an unreadable `@…` or an unreadable
  `::name`, not for a keyword or a symbol. A `{{…}}` item does not."
  [{:keys [v prose]}]
  (and (not prose)
       (block? v)
       (or (not= :error (first v))
           (let [src (str (nth v 2 nil))]
             (or (str/starts-with? src "[") (str/starts-with? src "@") (str/starts-with? src "::"))))))

(defn- row-of-blocks?
  "Does the content of the `[…]` from `i` to `e` of prose `s`, read in
  @parser/medn, hold one or more values whose role is a block and no value of
  any other role (@parser/bracket)?"
  [^String s i e]
  (binding [*unclosed* nil]
    (boolean
     (try (let [[items end] (read-items s (inc i) \] (text-pos s [0 0]) true)]
            (and (= end e) (seq items) (every? block-valued? items)))
          (catch #?(:clj Exception :cljs :default) _ nil)))))

(defn- bracket-unit
  "The `[…]` at `i` of prose `s`, when it is a @parser/bracket: its first item
  written as a keyword, an `@…` of @parser/refs or a `::name` of @parser/ids, or
  items that read as blocks. [end block? row?]: `block?` when it is a block that
  a bracket, `{…}` span or `::name` can glue to (@parser/glued), `row?` when it
  gives its items (@parser/bracket-gives); nil when it is no bracket, its `[`
  then text like any other character."
  [^String s i]
  (when-let [e (balanced-end s i)]
    (if-let [k (keyword-first s i)]
      [e (not (slashed-name? k)) false]
      (if-let [sh (shorthand-first s i)]
        [e (= :ok sh) false]
        (when (row-of-blocks? s i e) [e false true])))))

(defn- comment-end
  "Index where the `;;…` span of prose `s` that a run of `;` at `i` opens ends,
  or nil when it opens none (@parser/comment-open, @parser/comment-end): the
  run of two or more `;` stands at the start of `s` or after whitespace and
  is followed by whitespace or the end of `s`; the span runs to the end of the
  line, which is a `\n` of `s`."
  [^String s i]
  (when (and (= \; (nth s i))
             (or (zero? i) (whitespace? (nth s (dec i)))))
    (let [m (run-length s i \;)
          k (+ i m)]
      (when (and (>= m 2) (or (>= k (count s)) (whitespace? (nth s k))))
        (or (str/index-of s "\n" k) (count s))))))

(defn- prose-unit
  "The part of prose `s` at `i` that is read whole, so that no emphasis
  delimiter or closing partner lies inside it (@parser/partner-verbatim,
  @parser/partner-escaped, @parser/partner-spans, @parser/partner-refs):
  [end block?], `block?` when it is an inline block that a bracket or a `{…}`
  span right after it is glued to (@parser/glued); nil when `i` starts
  none. `glue` as in `ref-start?`."
  [^String s i glue]
  (case (nth s i)
    \\ (when (ascii-punct? (char-at s (inc i))) [(+ i 2) false])
    \` (if-let [e (code-span-end s i)] [e true] [(+ i (run-length s i \`)) false])
    \$ (if-let [k (math-close s i)] [(inc k) true] [(inc i) false])
    \{ (if-let [e (brace-span-end s i)] [e true] [(inc i) false])
    \[ (when-let [[e blk] (bracket-unit s i)] [e blk])
    \@ (if-let [e (ref-end s i glue)] [e true] (when (= \[ (char-at s (inc i))) [(+ i 2) false]))
    \: (when-let [e (id-end s i glue)] [e true])
    \; (when-let [e (comment-end s i)] [e false])
    nil))

(defn- read-bracket-vec
  "Read the `[…]` vector at `i` in medn: [{:v value} end]."
  [^String s i pos]
  (let [[items e] (read-items s (inc i) \] pos true)
        vs (mapv :v items)
        [head & more] items]
    (cond
      ;; a vector whose first item is `@…` or `::name` (@parser/medn-head)
      (and head (:shorthand head))
      (let [v (:v head)]
        (if (= :error (first v))
          [{:v (error-block (pos i) (second (second v)) (subs s i e))} e]
          (let [m   (meta v)
                blk (into v (map :v more))]
            [{:v (with-meta blk
                   (if (::block-range m)
                     (assoc m ::block-range [(pos i) (pos e)])
                     (assoc m ::range [(pos i) (pos e)])))}
             e])))
      ;; a keyword that is the tag, and unreadable: the whole block is one
      ;; error block (@parser/medn-unreadable)
      (and head (not (:prose head)) (str/starts-with? (:src head) ":") (slashed-name? (:src head)))
      [{:v (error-block (pos i) two-slashes (subs s i e))} e]
      (and head (not (:prose head)) (keyword? (:v head)))
      [{:v (with-meta vs
             (cond-> (if-let [{:keys [at src]} (and (= :id (:v head)) (seq more)
                                                    (not (:prose (first more)))
                                                    (keyword? (:v (first more)))
                                                    (nil? (namespace (:v (first more))))
                                                    (first more))]
                       ;; an id written out: its first child keyword (@parser/source-range),
                       ;; and the run that writes the block (@cli/analyze)
                       {::range [(pos at) (pos (+ at (count src)))] ::block-range [(pos i) (pos e)]}
                       {::range [(pos i) (pos e)]})
               ;; a reference written in medn: its target is its first child keyword
               (and (= :ref (:v head)) (seq more) (not (:prose (first more))) (keyword? (:v (first more))))
               (assoc ::targets (let [{:keys [at src]} (first more)]
                                  [[(pos at) (pos (+ at (count src)))]]))))}
       e]
      :else [{:v vs} e])))

(defn- read-next-non-discard
  "Read the next non-discarded medn item starting at `i` (skipping `#_`
  forms): [item end]."
  [^String s i pos]
  (loop [j (skip-ws s i)]
    (when (>= j (count s)) (throw (ex-info "unexpected end of input" {})))
    (let [[item e] (read-item s j pos)]
      (if (= :discard (:role item))
        (recur (skip-ws s e))
        [item e]))))

(defn- read-item
  "One medn item at `i`: [{:role :discard? :v value} end]."
  [^String s i pos]
  (let [n (count s)
        c (nth s i)
        d (when (< (inc i) n) (nth s (inc i)))]
    (cond
      (= c \") (let [e (or (string-end s i) (throw (ex-info "unclosed string" {})))]
                 [{:v (read-edn (subs s i e))} e])
      (= c \\) (let [e (token-end s (min n (+ i 2)))]
                 [{:v (read-edn (subs s i e))} e])
      (= c \[) (read-bracket-vec s i pos)
      (= c \() (let [[items e] (read-items s (inc i) \) pos true)]
                 [{:v (apply list (map :v items))} e])
      (= c \{) (let [[items e] (read-items s (inc i) \} pos false)
                     vs (mapv :v items)]
                 (when (odd? (count vs)) (throw (ex-info "a map needs a value for every key" {})))
                 [{:v (apply hash-map vs)} e])
      (= c \#)
      (cond
        (= d \{) (let [[items e] (read-items s (+ i 2) \} pos false)]
                   [{:v (set (map :v items))} e])
        (= d \_) (let [[_ e] (binding [*unclosed* nil]
                               (read-next-non-discard s (+ i 2) pos))]
                   [{:role :discard} e])
        (= d \#) (let [e (token-end s i)] [{:v (read-edn (subs s i e))} e])
        :else
        (let [t  (token-end s (inc i))
              nm (subs s (inc i) t)]
          (if (or (empty? nm) (slashes? nm))
            (throw (ex-info (str "unreadable #" nm) {}))
            (let [[item e] (read-next-non-discard s t pos)
                  v (:v item)]
              (if (and (#{"inst" "uuid"} nm) (string? v))
                [{:v (read-edn (str "#" nm " " (pr-str v)))} e]
                (let [sym (read-edn nm)]
                  (when-not (symbol? sym) (throw (ex-info (str "unreadable #" nm) {})))
                  [{:v (tagged-literal sym v)} e]))))))
      (= c \@) (if-let [[r e] (or (when (= d \[) (read-ref-bracket-or-error s i pos))
                                  (read-bare-ref s i pos))]
                 [{:v r :shorthand true} e]
                 (throw (ex-info "a reference needs a name after @" {})))
      (and (= c \:) (= d \:))
      (if-let [[id-blk e] (read-bare-id s i pos)]
        [{:v id-blk :shorthand true} e]
        (let [e (token-end s i)]
          [{:v (read-edn (subs s i e))} e]))
      (#{\) \] \}} c) (throw (ex-info (str "unexpected " c) {}))
      :else (let [e   (token-end s i)
                  e   (if (= \: c)
                        (let [tok (subs s i e)
                              k   (str/index-of tok "::")]
                          (if (and k (> k 1) (bare-id-name s (+ i k)))
                            (+ i k)
                            e))
                        e)
                  tok (subs s i e)]
              (when (= e i) (throw (ex-info (str "unreadable " c) {})))
              (if (slashed-name? tok)
                [{:v (error-block (pos i) two-slashes tok)} e]
                [{:v (read-edn tok)} e])))))

(defn- error-message [e]
  (or (ex-message e) (str e)))

(defn- read-bracket-safe
  "Read the balanced `[…]` bracket from `i` to `e` in medn, returning its value
  or an `:error` block when unreadable (@parser/parse-total)."
  [^String s i e pos]
  (try (first (let [[item end] (read-bracket-vec s i pos)]
                (when (not= end e) (throw (ex-info "bracket ended early" {})))
                [(:v item) end]))
       (catch #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) ex
         (error-block (pos i) (error-message ex) (subs s i e)))
       (catch #?(:clj Exception :cljs :default) ex
         (error-block (pos i) (error-message ex) (subs s i e)))))

;; ---------------------------------------------------------------------------
;; prose (@parser/inlines, @parser/edn-in-prose)
;; ---------------------------------------------------------------------------

(def ^:private emph-tags
  {"**" :b "_" :i "~~" :s})

(defn- emph-at
  "The emphasis delimiter at `i` (`**`, `_`, `~~`), or nil."
  [^String s i]
  (let [c (nth s i)]
    (cond
      (and (= c \*) (= \* (char-at s (inc i)))) "**"
      (= c \_) "_"
      (and (= c \~) (= \~ (char-at s (inc i)))) "~~"
      :else nil)))

(defn- delimiter-pairs
  "How the emphasis delimiters (`**`, `_`, `~~`) of prose `s` pair
  (@parser/partner-emphasis, @parser/partner-nesting):
  {:pairs {open-start {:oe :cs :ce :tag}} :unclosed {start delim}}, indices
  into `s`."
  [^String s]
  (let [n         (count s)
        word?     #(and % (letter-or-digit? %))
        innermost (fn [stack d] (last (keep-indexed #(when (= d (:d %2)) %1) stack)))
        mark-left (fn [unclosed entries]
                    (into unclosed (for [{:keys [pos d]} entries] [pos d])))]
    (loop [i 0, glue -1, stack [], pairs {}, unclosed {}]
      (if (>= i n)
        {:pairs pairs :unclosed (mark-left unclosed stack)}
        (if-let [[e blk] (prose-unit s i glue)]
          (recur e (if blk e -1) stack pairs unclosed)
          (if-let [d (emph-at s i)]
            (let [w       (count d)
                  prv     (char-at s (dec i))
                  nxt     (char-at s (+ i w))
                  intra?  (and (= d "_") (word? prv) (word? nxt))
                  close?  (and (not intra?) (boolean prv) (not (whitespace? prv)))
                  open?   (and (not intra?) (boolean nxt) (not (whitespace? nxt)))
                  k       (when close? (innermost stack d))
                  o       (when k (stack k))]
              (if (and o (> i (+ (:pos o) w)))
                (recur (+ i w) (+ i w)
                       (subvec stack 0 k)
                       (assoc pairs (:pos o) {:oe (+ (:pos o) w) :cs i :ce (+ i w) :tag (emph-tags d)})
                       (mark-left unclosed (subvec stack (inc k))))
                (recur (+ i w) -1
                       (cond-> stack open? (conj {:pos i :d d}))
                       pairs
                       unclosed)))
            (recur (inc i) -1 stack pairs unclosed)))))))

(def ^:private prose-special
  "The characters a branch of `inline` other than plain text may start at."
  #"[\\`$*_~\[{@;:]")

(defn- sb-length [sb]
  #?(:clj (.length ^StringBuilder sb) :cljs (.getLength ^StringBuffer sb)))

(defn- flush-text [sb out]
  (if (pos? (sb-length sb))
    (let [t #?(:clj (.toString ^StringBuilder sb) :cljs (.toString sb))]
      #?(:clj (.setLength ^StringBuilder sb 0) :cljs (.clear ^StringBuffer sb))
      (conj out t))
    out))

(defn- tidy
  "Merge adjacent strings and drop empty ones."
  [kids]
  (vec (remove #(= "" %)
               (reduce (fn [acc k]
                         (if (and (string? k) (string? (peek acc)))
                           (conj (pop acc) (str (peek acc) k))
                           (conj acc k)))
                       [] kids))))

(defn- ranged
  "`x` with the @parser/source-range [start end], when it is a block that
  carries none yet."
  [x start end]
  (if (and (block? x) (not (::range (meta x))))
    (vary-meta x assoc ::range [start end])
    x))

(defn- widen
  "Block `b` with its @parser/source-range running to `end`."
  [b end]
  (let [m (meta b)]
    (cond
      (::block-range m) (vary-meta b assoc-in [::block-range 1] end)
      (::range m)       (vary-meta b assoc-in [::range 1] end)
      :else             b)))

(defn- glue-target?
  "Is `x`, the last block read from prose, one that a bracket or a `{…}` span
  right after it is glued to (@parser/glued)?"
  [x]
  (and (block? x) (not= :error (first x))))

(defn- inline
  "Read prose `s` (@parser/prose): its children. `pos` maps an index of `s` to
  [line col]."
  ([s pos]
   (let [{:keys [pairs unclosed]} (delimiter-pairs s)]
     (inline s pos pairs unclosed 0)))
  ([^String s pos pairs unclosed off]
   (let [n  (count s)
         sb #?(:clj (StringBuilder.) :cljs (StringBuffer.))
         #?(:clj ^java.util.regex.Matcher special :cljs special)
         #?(:clj (re-matcher prose-special s) :cljs (js/RegExp. (.-source prose-special) "g"))]
     (loop [i 0, out [], glue -1]
       (if (>= i n)
         (tidy (flush-text sb out))
         (let [c (nth s i)
               emit (fn [node e] [(conj (flush-text sb out) (ranged node (pos i) (pos e))) e])]
           (cond
             ;; an escape: the character alone, as text (@parser/edn-escape)
             (and (= c \\) (ascii-punct? (char-at s (inc i))))
             (do (.append sb (char-at s (inc i))) (recur (+ i 2) out -1))

             (= c \`)
             (if-let [e (code-span-end s i)]
               (let [m (run-length s i \`)
                     [out e] (emit [:code (code-body (subs s (+ i m) (- e m)))] e)]
                 (recur e out e))
               (let [m (run-length s i \`)]
                 (unclosed! (pos i) (apply str (repeat m \`)))
                 (.append sb (subs s i (+ i m)))
                 (recur (+ i m) out -1)))

             (= c \$)
             (if-let [k (math-close s i)]
               (let [[out e] (emit [:code [:lang :math] (subs s (inc i) k)] (inc k))]
                 (recur e out e))
               (do (unclosed! (pos i) "$")
                   (.append sb c)
                   (recur (inc i) out -1)))

             ;; a `{…}` span (@parser/inline-pairs), or, glued to a block, the
             ;; items its text gives (@parser/span-glued, @parser/bracket-glued)
             (= c \{)
             (if-let [e (brace-span-end s i)]
               (if (and (= glue i) (glue-target? (peek out)))
                 (let [prev (peek out)
                       kids (read-nested-text s (inc i) (dec e) pos)]
                   (recur e (conj (pop out) (widen (with-meta (into prev kids) (meta prev)) (pos e))) e))
                 (let [inner (inline (subs s (inc i) (dec e)) (shift-pos pos (inc i)))
                       [out e] (emit (into [:span] inner) e)]
                   (recur e out e)))
               (do (unclosed! (pos i) "{")
                   (.append sb c)
                   (recur (inc i) out -1)))

             ;; a `;;…` span (@parser/comment-open, @parser/comment-trim)
             (= c \;)
             (if-let [e (comment-end s i)]
               (let [m (run-length s i \;)
                     [out e] (emit [:comment (str/trim (subs s (+ i m) e))] e)]
                 (recur e out -1))
               (do (.append sb c) (recur (inc i) out -1)))

             ;; emphasis delimiters (`**`, `_`, `~~`)
             (#{\* \_ \~} c)
             (if-let [{:keys [oe cs ce tag]} (get pairs (+ off i))]
               (let [lo    (- oe off)
                     inner (inline (subs s lo (- cs off)) (shift-pos pos lo) pairs unclosed oe)
                     [out e] (emit (into [tag] inner) (- ce off))]
                 (recur e out e))
               (if-let [d (get unclosed (+ off i))]
                 (do (unclosed! (pos i) d)
                     (.append sb ^String d)
                     (recur (+ i (count d)) out -1))
                 (do (.append sb c) (recur (inc i) out -1))))

             ;; a bracket `[…]` (@parser/bracket-gives, @parser/bracket-glued, @parser/bracket-place)
             ;; any other `[` is text (@parser/edn-text); one that would begin a
             ;; bracket had it a `]` leaves the text not well-formed, as
             ;; escalations/esc-unbalanced-bracket-well-formed.medl reads it
             (= c \[)
             (let [glued? (and (= glue i) (glue-target? (peek out)))]
               (if-let [[e blk] (bracket-unit s i)]
                 (let [v     (read-bracket-safe s i e pos)
                       items (if (block? v) [v] v)]
                   (if glued?
                     (let [prev (peek out)]
                       (recur e (conj (pop out) (widen (with-meta (into prev items) (meta prev)) (pos e))) e))
                     (let [out (into (flush-text sb out) (map #(ranged % (pos i) (pos e)) items))]
                       (recur e out (if blk e -1)))))
                 (do (when (and (nil? (balanced-end s i))
                                (#{\: \[ \@} (char-at s (loop [k (inc i)]
                                                          (if (and (< k n) (whitespace? (nth s k))) (recur (inc k)) k)))))
                       (unclosed! (pos i) "["))
                     (.append sb c)
                     (recur (inc i) out -1))))

             ;; a bare `::name` id (@parser/id-at, @parser/id-error, @parser/id-glued, @parser/bracket-glued)
             (and (= c \:) (= \: (char-at s (inc i))))
             (if (id-start? s i glue)
               (if-let [[node e] (read-bare-id s i pos)]
                 (if (and (= glue i) (glue-target? (peek out)))
                   (let [prev (peek out)]
                     (recur e (conj (pop out) (widen (with-meta (conj prev node) (meta prev)) (pos e))) e))
                   (let [[out e] (emit node e)]
                     (recur e out (if (glue-target? node) e -1))))
                 (do (.append sb "::") (recur (+ i 2) out -1)))
               (do (.append sb c) (recur (inc i) out -1)))

             ;; a reference or link written `@[…]` (@parser/ref-bracket)
             (and (= c \@) (= \[ (char-at s (inc i))))
             (if (ref-bracket-end s (inc i))
               (let [[node e] (read-ref-bracket-or-error s i pos)
                     [out e] (emit node e)]
                 (recur e out e))
               (do (unclosed! (pos i) "@[")
                   (.append sb "@[")
                   (recur (+ i 2) out -1)))

             ;; a link (@parser/ref-url) or a bare reference (@parser/ref-at)
             (= c \@)
             (if (ref-start? s i glue)
               (if-let [[node e] (read-bare-ref s i pos)]
                 (let [[out e] (emit node e)]
                   (recur e out e))
                 (do (.append sb c) (recur (inc i) out -1)))
               ;; a glued `@name` stays text (@parser/ref-glued)
               (do (.append sb c)
                   (recur (inc i) out -1)))

             ;; text up to the next special character
             :else (let [e #?(:clj (if (.find special (int (inc i))) (.start special) n)
                              :cljs (do (set! (.-lastIndex special) (inc i))
                                        (if-let [m (.exec special s)] (.-index m) n)))]
                     #?(:clj (.append ^StringBuilder sb s (int i) (int e)) :cljs (.append sb (subs s i e)))
                     (recur e out -1)))))))))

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
      (case (nth l i)
        \space (recur (inc i) (inc col))
        \tab   (recur (inc i) (* tab-width (inc (quot col tab-width))))
        [col i])
      [col i])))

(defn- parse-fence-items
  "Parse zero or more balanced brackets and `::name` ids from `start` to the end
  of trimmed line `t`: [[kind start end] …] (`kind` `:bracket` or `:id`), or nil
  if anything else stands there. When `allow-ws?` is false (closing fence line),
  no whitespace may appear before or between items (@parser/fence)."
  [^String t start allow-ws?]
  (let [n (count t)
        skip (fn [k] (if allow-ws?
                       (loop [k k] (if (and (< k n) (#{\space \tab} (nth t k))) (recur (inc k)) k))
                       k))]
    (loop [j (skip start), acc []]
      (cond
        (>= j n) acc
        (= \[ (nth t j)) (when-let [e (balanced-end t j)]
                           (recur (skip e) (conj acc [:bracket j e])))
        (= \: (nth t j)) (when-let [nm (bare-id-name t j)]
                           (let [e (+ j 2 (count nm))]
                             (recur (skip e) (conj acc [:id j e]))))
        :else nil))))

(defn- fence-lang
  "The optional language right after three backticks of `tt`: characters other
  than whitespace, backtick and `[`, up to a `::` (@parser/fence)."
  [^String tt]
  (let [n (count tt)]
    (loop [j 3]
      (cond
        (>= j n) (subs tt 3 j)
        (let [c (nth tt j)] (or (whitespace? c) (= \` c) (= \[ c))) (subs tt 3 j)
        (and (= \: (nth tt j)) (= \: (char-at tt (inc j)))) (subs tt 3 j)
        :else (recur (inc j))))))

(defn- fence-open
  "If trimmed line `tt` opens a fence (@parser/fence), return
  {:delim :lang :lang-src :lang-off :brackets}; else nil."
  [^String tt]
  (cond
    (str/starts-with? tt "```")
    (let [lang (fence-lang tt)]
      (when-let [bs (parse-fence-items tt (+ 3 (count lang)) true)]
        {:delim "```" :lang (when (seq lang) (keyword lang))
         :lang-src (when (seq lang) lang) :lang-off 0 :brackets bs}))

    (str/starts-with? tt "$$")
    (when-let [bs (parse-fence-items tt 2 true)]
      {:delim "$$" :lang :math :lang-src nil :lang-off nil :brackets bs})

    :else nil))

(defn- breaks?
  "Does line `l` end the search for every `]` that would balance a `[` above
  it: is it blank, or would it open a @parser/fence read on its own
  (@parser/partner-break)?"
  [^String l]
  (or (str/blank? l)
      (let [[_ c0] (indent-of l)] (some? (fence-open (str/trimr (subs l c0)))))))

(defn- fence-lines
  "The text of the fence line that starts with `delim` at line `j`, read as
  one line with the lines its brackets close on (@parser/bracket-lines), each
  trimmed of the whitespace that ends it: [text last-line] while `done?` does
  not hold of the text, the lines it goes on over before then; nil when it
  never does."
  [lines j ^String delim done?]
  (let [l (nth lines j)
        [_ c0] (indent-of l)
        tt (str/trimr (subs l c0))]
    (when (str/starts-with? tt delim)
      (loop [j j, text tt]
        (if-let [r (done? text)]
          [r j c0]
          (let [k (inc j)]
            (when (and (< k (count lines)) (not (breaks? (nth lines k)))
                       (str/includes? (subs text (count delim)) "["))
              (recur k (str text "\n" (str/trimr (nth lines k)))))))))))

(defn- fence-close
  "If line `k` closes a fence opened by `delim` (@parser/fence), return
  {:col :text :brackets :last}; else nil."
  [lines k ^String delim]
  (when-let [[[text bs] j c0] (fence-lines lines k delim
                                           #(some->> (parse-fence-items % (count delim) false) (vector %)))]
    {:line k :col c0 :text text :brackets bs :last j}))

(defn- may-be-bracket?
  "Can the `[` at `at` of `text` begin a @parser/bracket, as far as `text`
  shows: with no first item yet, or one that starts as a keyword, an `@…`, a
  `::name`, a block or `#_`?"
  [^String text at]
  (let [j (skip-ws text (inc at))]
    (or (>= j (count text)) (boolean (#{\: \# \[ \@ \{} (nth text j)))))) 

(defn- extend-bracket
  "The `[…]` at `at` of `text`, which ends on line `j`, when it is a
  @parser/bracket: [text end last-line block?], `text` extended over the
  lines up to the one its `]` stands on (@parser/bracket-balance), which no
  blank line or fence line comes before (@parser/partner-break); nil when it
  is no bracket."
  [lines j ^String text at]
  (let [n (count lines)]
    (loop [j j, text text]
      (when (may-be-bracket? text at)
        (if (balanced-end text at)
          (when-let [[e blk] (bracket-unit text at)] [text e j blk])
          (let [k (inc j)]
            (when (and (< k n) (not (breaks? (nth lines k))))
              (recur k (str text "\n" (nth lines k))))))))))

(defn- extend-brace
  "The `{…}` span at `at` of `text`, which ends on line `j`, glued to a block:
  [text end last-line], `text` extended over the lines up to the one its `}`
  stands on (@parser/bracket-balance), which no blank line or fence line comes
  before (@parser/partner-break); nil when no `}` balances it."
  [lines j ^String text at]
  (let [n (count lines)]
    (loop [j j, text text]
      (if-let [e (brace-span-end text at)]
        [text e j]
        (let [k (inc j)]
          (when (and (< k n) (not (breaks? (nth lines k))))
            (recur k (str text "\n" (nth lines k)))))))))

(defn- emphasis-ends
  "The index after each emphasis delimiter of prose `s` that closes one."
  [^String s]
  (set (map :ce (vals (:pairs (delimiter-pairs s))))))

(defn- join-brackets
  "`text`, read in @parser/prose from `from` and ending on line `j`, extended
  over the later lines that each @parser/bracket starting in it, and each
  `{…}` span glued to a block, closes on, so that they are read as one line
  (@parser/bracket-lines): [text last-line]."
  [lines j ^String text from]
  (loop [text text, j j, k from, glue -1, ends (emphasis-ends text)]
    (if (>= k (count text))
      [text j]
      (let [c (nth text k)]
        (cond
          (= \[ c)
          (if-let [[text' e j' blk] (extend-bracket lines j text k)]
            (recur text' j' e (if blk e -1) (if (= j j') ends (emphasis-ends text')))
            (recur text j (inc k) -1 ends))

          (and (= \{ c) (or (= glue k) (contains? ends k)))
          (if-let [[text' e j'] (extend-brace lines j text k)]
            (recur text' j' e e (if (= j j') ends (emphasis-ends text')))
            (recur text j (inc k) -1 ends))

          :else
          (if-let [[e blk] (prose-unit text k (if (contains? ends k) k -1))]
            (recur text j e (if blk e -1) ends)
            (recur text j (inc k) -1 ends)))))))

(defn- silent-opener?
  "Does the bracket from 0 to `e` of `text` read as a @block/block, or fail to
  read, an error block standing in its place (@parser/parse-total)?"
  [^String text e]
  (let [pos (text-pos text [0 0])]
    (binding [*unclosed* nil]
      (let [v (try (first (let [[item end] (read-bracket-vec text 0 pos)]
                            (when (= end e) [(:v item)])))
                   (catch #?(:clj Exception :cljs :default) _ ::error))]
        (or (= v ::error) (block? v))))))

(defn- extend-glued
  "Extend `text` (ending on line `j`) past any brackets, `{…}` spans and
  `::name` ids glued at `e`: [text e j]."
  [lines j ^String text e]
  (loop [text text, e e, j j]
    (if-let [[text' e' j'] (case (char-at text e)
                             \[ (extend-bracket lines j text e)
                             \{ (extend-brace lines j text e)
                             \: (when-let [nm (bare-id-name text e)]
                                  [text (+ e 2 (count nm)) j])
                             nil)]
      (recur text' e' j')
      [text e j])))

(defn- extend-opener
  "If line `i` (at col `c0`) starts with an @parser/opener (a bracket that is a
  @block/block, or a `::name` of @parser/ids with nothing but what is glued to
  it on its line, plus any brackets, `{…}` spans or `::name`s glued to it),
  read as one line with the lines its brackets, and those in the text after
  them, close on (@parser/bracket-lines), return
  {:raw-text :trail :trail-off :last :full}; else nil."
  [lines i c0]
  (let [t (subs (nth lines i) c0)]
    (cond
      (str/starts-with? t "[")
      (when-let [[text e j] (extend-bracket lines i t 0)]
        (when (silent-opener? text e)
          (let [[text e j] (extend-glued lines j text e)
                [full j] (join-brackets lines j text e)]
            {:raw-text (subs full 0 e) :trail (str/trimr (subs full e)) :trail-off e :last j :full full})))

      (str/starts-with? t "::")
      (when-let [nm (bare-id-name t 0)]
        (let [e0 (+ 2 (count nm))
              [text e j] (extend-glued lines i t e0)]
          (when (str/blank? (subs text e))
            {:raw-text (subs text 0 e) :trail "" :trail-off e :last j :full text})))

      :else nil)))

(defn- read-opener
  "Read the opener (first bracket or `::name`, and all brackets, `{…}` spans and
  `::name`s glued to it) in `raw-text`, starting at `[line col]`: the resulting
  block."
  [^String raw-text pos]
  (let [n (count raw-text)
        [b0 e0] (if (str/starts-with? raw-text "::")
                  (read-bare-id raw-text 0 pos)
                  (let [e (balanced-end raw-text 0)]
                    [(read-bracket-safe raw-text 0 e pos) e]))]
    (loop [b b0, at e0]
      (if (< at n)
        (let [[e items] (case (nth raw-text at)
                          \{ (let [e (brace-span-end raw-text at)]
                               [e (read-nested-text raw-text (inc at) (dec e) pos)])
                          \: (let [[id-blk e] (read-bare-id raw-text at pos)]
                               [e [id-blk]])
                          (let [[e] (bracket-unit raw-text at)
                                v (read-bracket-safe raw-text at e pos)]
                            [e (if (block? v) [v] v)]))]
          (recur (widen (with-meta (into b items) (meta b)) (pos e)) e))
        b))))

(defn- classify
  "Records for `lines`: the kind of each line, with what it carries.
  Multi-line records (fences, and lines read as one with the lines their
  brackets close on) consume their lines."
  [lines]
  (let [n (count lines)]
    (loop [i 0, out []]
      (if (>= i n)
        out
        (let [l (nth lines i)
              [indent c0] (indent-of l)
              t   (subs l c0)
              tt  (str/trimr t)
              rec {:indent indent :line i :col c0}
              opening (when (re-find #"^(?:```|\$\$)" tt)
                        (let [f #(some-> (fence-open %) (assoc :text %))]
                          (or (fence-lines lines i "```" f) (fence-lines lines i "$$" f))))]
          (cond
            (str/blank? l) (recur (inc i) (conj out {:kind :blank :line i}))

            ;; a fence (@parser/fence)
            opening
            (let [[{:keys [delim lang lang-src lang-off brackets] open-text :text} open-last] opening
                  found (some #(fence-close lines % delim) (range (inc open-last) n))
                  close (if found (:line found) n)
                  strip (fn [bl] (let [[_ k] (indent-of bl)] (subs bl (min k c0))))
                  body  (str/join "\n" (map strip (subvec lines (inc open-last) (min close n))))]
              (recur (inc (if found (:last found) close))
                     (conj out (assoc rec :kind :fence :lang lang :lang-src lang-src :lang-off lang-off
                                      :open-text open-text :open-brackets brackets
                                      :close-line (when found close) :close-col (:col found)
                                      :close-text (:text found) :close-brackets (:brackets found)
                                      :body body :last (if found (:last found) (dec n))))))

            ;; `#` characters, and whitespace or the end of the line (@parser/markers)
            (re-matches #"(#+)(?:\s+.*)?" tt)
            (let [lead (count (re-find #"^#+\s*" t))
                  [text j] (join-brackets lines i (subs t lead) 0)]
              (recur (inc j) (conj out (assoc rec :kind :heading :level (count (re-find #"^#+" t))
                                              :text (str/trimr text) :text-col (+ c0 lead) :last j))))

            ;; a bracket or `::name` at the start of a line: an opener, or prose
            (and (or (str/starts-with? t "[") (str/starts-with? t "::")) (extend-opener lines i c0))
            (let [{:keys [raw-text trail trail-off last full]} (extend-opener lines i c0)]
              (if (str/blank? trail)
                (recur (inc last) (conj out (assoc rec :kind :form :raw-text raw-text :last last)))
                (let [lead (- (count trail) (count (str/triml trail)))
                      [tl tc] ((text-pos full [i c0]) (+ trail-off lead))]
                  (recur (inc last) (conj out (assoc rec :kind :opener :raw-text raw-text
                                                     :text (str/triml trail) :text-line tl :text-col tc
                                                     :last last))))))

            ;; `-` or `n.` and whitespace (@parser/markers)
            (re-matches #"(-|\d+\.)\s+.*" tt)
            (let [[_ _ num] (re-matches #"(-|(\d+)\.)\s+(.*)" tt)
                  lead (count (re-find #"^(?:-|\d+\.)\s+" tt))
                  [text j] (join-brackets lines i (subs t lead) 0)]
              (recur (inc j) (conj out (assoc rec :kind :item :ordered (some? num)
                                              :start (some-> num parse-long)
                                              :text (if (= j i) (subs tt lead) text)
                                              :text-col (+ c0 lead) :last j))))

            :else
            (let [[text j] (join-brackets lines i t 0)]
              (recur (inc j) (conj out (assoc rec :kind :prose :text text :last j))))))))))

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

(defn- line-pos [rec text-col] (fn [i] [(or (:text-line rec) (:line rec)) (+ text-col i)]))

(declare build-kids node-range)

(defn- last-line
  "The last line a node and the nodes nested in it were read from."
  [nd]
  (reduce max (or (:last nd) (:line nd)) (map last-line (:kids nd))))

(defn- node-range
  "The source range a line node and its nested lines were read from."
  [nd]
  (let [l (last-line nd)]
    [[(:line nd) (:col nd)] [l (count (nth *src-lines* l ""))]]))

(defn- group-range
  "The @parser/source-range of the lines `nodes` join into one block."
  [nodes]
  [(first (node-range (first nodes))) (second (node-range (last nodes)))])

(defn- head-block
  "What a line's text gives the block it opens when the text is its head
  (@parser/line-marker): `[[:h …]]`, or `[]` when empty."
  [rec]
  (if (seq (:text rec))
    (let [pos  (if (str/includes? (:text rec) "\n")
                 (text-pos (:text rec) [(or (:text-line rec) (:line rec)) (:text-col rec)])
                 (line-pos rec (:text-col rec)))
          kids (inline (:text rec) pos)
          end  (pos (count (:text rec)))]
      [(with-meta (into [:h] kids) {::range [(pos 0) end]})])
    []))

(defn- without-tags
  "The children `given` less each whose tag one of `have` already has
  (@parser/join-parent)."
  [given have]
  (let [tags (set (keep #(when (block? %) (first %)) have))]
    (remove #(and (block? %) (tags (first %))) given)))

(defn- finish
  "A block of `tag`: the children its marker gives first (@parser/marker-children),
  then those the joins of its child lines give it (@parser/join-parent), then
  `lead` and the blocks of its child lines."
  [tag marker lead {:keys [kids given]}]
  (into [tag] (concat marker (without-tags given marker) lead kids)))

(defn- verbatim-runs
  "[start end] of each part of prose `s` where line-ending whitespace is kept
  verbatim (@parser/verbatim, @parser/line-end): code spans, math spans,
  brackets (which may hold medn strings), and references (display strings)."
  [^String s]
  (let [n (count s)]
    (loop [i 0, glue -1, out []]
      (if (>= i n)
        out
        (let [c (nth s i)
              [e blk] (when (not= c \{) (prose-unit s i -1))]
          (if (and e (> e (inc i)) (not= c \\) (or blk (= c \[)))
            (recur e (if blk e -1) (conj out [i e]))
            (recur (or e (inc i)) (if blk e -1) out)))))))

(defn- drop-line-ends
  "`segs` with the whitespace that ends each prose line dropped, unless the
  text joined with newlines holds it in a verbatim part (@parser/line-end)."
  [segs]
  (let [ends (reduce (fn [[at out] {:keys [text]}]
                       (let [at (cond-> at (pos? at) inc)
                             w  (count text)]
                         [(+ at w) (conj out (+ at w))]))
                     [0 []] segs)
        joined (str/join "\n" (map :text segs))
        runs (verbatim-runs joined)]
    (mapv (fn [seg end]
            (if (not (some (fn [[a b]] (and (<= a (dec end)) (< (dec end) b))) runs))
              (update seg :text str/trimr)
              seg))
          segs (second ends))))

(defn- prose-joined
  "The text of a run of continued lines `segs` ({:text :line :col}), joined
  with a newline: [text pos]."
  [segs]
  (loop [segs (drop-line-ends segs), sb #?(:clj (StringBuilder.) :cljs (StringBuffer.)), spans []]
    (if-let [{:keys [text line col]} (first segs)]
      (do (when (pos? (sb-length sb)) (.append sb "\n"))
          (let [start (sb-length sb)
                seg-pos (if (str/includes? text "\n")
                          (text-pos text [line col])
                          (fn [k] [line (+ col k)]))]
            (.append sb text)
            (recur (rest segs) sb (conj spans [start seg-pos]))))
      [(.toString sb)
       (fn [i]
         (if-let [[start seg-pos] (last (filter #(<= (first %) i) spans))]
           (seg-pos (- i start))
           [0 0]))])))

(defn- seg-of
  "The segment {:text :line :col} of a `:prose`, `:form`, or `:item` node."
  [nd]
  (case (:kind nd)
    :item  {:text (:text nd) :line (:line nd) :col (:text-col nd)}
    :form  {:text (:raw-text nd) :line (:line nd) :col (:col nd)}
    :prose {:text (:text nd) :line (:line nd) :col (:col nd)}))

(defn- item-block
  "Build an `:item` block from `nd` and its continuation siblings `conts`
  (@parser/continue)."
  [nd conts]
  (let [all   (cons nd conts)
        last* (last all)
        [text pos] (prose-joined (mapv seg-of all))
        kids  (inline text pos)]
    (ranged (finish :item [] kids (build-kids (:kids last*) {:tag :item}))
            (first (node-range nd)) (second (node-range last*)))))

(defn- close-group
  "Realize the open join `g`: its block, or, when it joins into its parent
  (@parser/join-parent), its children and the children its join gives the
  parent: {:kids [...] :given [...]}."
  [g]
  (case (:type g)
    :prose (let [[text pos] (prose-joined (:segs g))
                 kids (concat (inline text pos) (:after g))]
             (if (:into g)
               {:kids (vec kids)}
               {:kids [(apply ranged (into [:p] kids) (group-range (:nodes g)))]}))
    :item  (let [given (cond-> [] (:ordered g) (conj [:ordered])
                         (and (:ordered g) (not= 1 (:start g 1))) (conj [:start (:start g)]))]
             (if (:into g)
               {:kids (:items g) :given given}
               {:kids [(apply ranged (into [:list] (concat given (:items g))) (group-range (:nodes g)))]}))))

(defn- fence-brackets
  "Read the items `bs` (`[[kind start end] …]`) on fence line `line-text` at
  `[line col]`; a bracket may go on over later lines (@parser/bracket-lines).
  A bracket gives what @parser/bracket-gives says, a `::name` what @parser/ids
  says, and any other `[…]` is an error block (@parser/code-fence)."
  [line-text line col bs]
  (let [pos (text-pos line-text [line col])]
    (vec (mapcat (fn [[kind a b]]
                   (if (= :id kind)
                     [(first (read-bare-id line-text a pos))]
                     (if (bracket-unit line-text a)
                       (let [v (read-bracket-safe line-text a b pos)]
                         (if (block? v) [v] v))
                       [(error-block (pos a) "a [...] on a fence line is a block or a row of blocks"
                                     (subs line-text a b))])))
                 bs))))

(defn- block-of
  "The blocks a standalone block line makes, with its kids."
  [nd]
  (case (:kind nd)
    :heading (let [lead (head-block nd)]
               [(ranged (finish :sec [] lead (build-kids (:kids nd) {:tag :sec}))
                        (first (node-range nd)) (second (node-range nd)))])
    :opener  (let [form (read-opener (:raw-text nd) (text-pos (:raw-text nd) [(:line nd) (:col nd)]))
                   m    (meta form)
                   tag  (first form)
                   lead (head-block nd)]
               [(with-meta (finish tag (vec (rest form)) lead (build-kids (:kids nd) {:tag tag :block-line true}))
                  (if (::block-range m)
                    (assoc m ::block-range (node-range nd))
                    (assoc m ::range (node-range nd))))])
    :form    (let [form (read-opener (:raw-text nd) (text-pos (:raw-text nd) [(:line nd) (:col nd)]))
                   m    (meta form)]
               [(with-meta (finish (first form) (vec (rest form)) [] (build-kids (:kids nd) {:tag (first form) :block-line true}))
                  (if (::block-range m)
                    (assoc m ::block-range (node-range nd))
                    (assoc m ::range (node-range nd))))])
    :fence   (let [open-vals  (fence-brackets (:open-text nd) (:line nd) (:col nd) (:open-brackets nd))
                   close-vals (when (:close-brackets nd)
                                (fence-brackets (:close-text nd) (:close-line nd) (:close-col nd) (:close-brackets nd)))
                   kids       (:kids (build-kids (:kids nd) {:tag :code-block}))
                   [start end] (node-range nd)]
               [(ranged
                 (into [:code-block]
                       (concat (when-let [k (:lang nd)]
                                 [(if (edn-value? k)
                                    (if-let [src (:lang-src nd)]
                                      (let [p (line-pos nd (+ (:col nd) 3 (:lang-off nd)))]
                                        (ranged [:lang k] (p 0) (p (count src))))
                                      [:lang k])
                                    (error-block [(:line nd) (+ (:col nd) 3)] "the language does not read back as EDN" (name k)))])
                               open-vals [(:body nd)] close-vals kids))
                 start end)])))

(defn- take-continuations
  "Collect sibling `:prose` or `:form` lines immediately continuing `nd`
  (@parser/continue): [conts remaining-nodes]."
  [nd more]
  (if (seq (:kids nd))
    [[] more]
    (loop [more more, conts []]
      (if-let [nx (first more)]
        (if (and (not (:gap nx)) (#{:prose :form} (:kind nx)))
          (if (seq (:kids nx))
            [(conj conts nx) (next more)]
            (recur (next more) (conj conts nx)))
          [conts more])
        [conts more]))))

(defn- build-kids
  "The blocks of sibling nodes under a parent `{:tag t :block-line b}`:
  {:kids [...] :given [...]}, `given` the children its joins give the parent."
  [nodes {:keys [tag block-line]}]
  (loop [nodes (seq nodes), out [], g nil, given []]
    (let [close (fn [out g]
                  (if g
                    (let [r (close-group g)] [(into out (:kids r)) (:given r)])
                    [out nil]))]
      (if-let [nd (first nodes)]
        (let [gap  (:gap nd)
              kind (:kind nd)
              [out g given] (if (and gap g)
                              (let [[out a] (close out g)] [out nil (into given a)])
                              [out g given])]
          (cond
            ;; `:prose`, or a `:form` continuing an open `:prose` group (@parser/continue)
            (or (= kind :prose) (and (= kind :form) g (= :prose (:type g))))
            (let [[out g given] (if (and g (not= :prose (:type g)))
                                  (let [[out a] (close out g)] [out nil (into given a)])
                                  [out g given])
                  g    (or g {:type :prose :into (and block-line (= tag :p)) :segs [] :after [] :nodes []})
                  g    (-> g (update :nodes conj nd) (update :segs conj (seg-of nd)))
                  kids (:kids nd)]
              (if (seq kids)
                ;; a child of the joined block ends the join (@parser/join-break)
                (let [r (build-kids kids {:tag :p})
                      g (update g :after into (:kids r))
                      [out a] (close out g)]
                  (recur (next nodes) out nil (into given a)))
                (recur (next nodes) out g given)))

            ;; `:item`, with any immediately following continuation lines (@parser/continue)
            (= kind :item)
            (let [same? (and g (= :item (:type g)) (= (:ordered g) (:ordered nd)))
                  [out g given] (if (and g (not same?))
                                  (let [[out a] (close out g)] [out nil (into given a)])
                                  [out g given])
                  g     (or g {:type :item :into (and block-line (= tag :list))
                               :items [] :ordered (:ordered nd) :start (:start nd) :nodes []})
                  [conts more] (take-continuations nd (next nodes))
                  g     (-> g
                            (update :nodes into (cons nd conts))
                            (update :items conj (item-block nd conts)))]
              (recur more out g given))

            ;; any other block line closes an open join
            :else
            (let [[out a] (close out g)
                  given (into given a)]
              (if (and (= kind :heading) (= 1 (:level nd)))
                ;; `#` heads the document, wherever it stands (@parser/heading)
                (let [lead (head-block nd)]
                  (recur (next nodes) (-> out (into lead) (into (:kids (build-kids (:kids nd) {:tag :doc}))))
                         nil given))
                (recur (next nodes) (into out (block-of nd)) nil given)))))
        (let [[out a] (close out g)]
          {:kids out :given (into given a)})))))

(defn- parse-lines
  "Kids and given children of a run of lines read as medl."
  [lines tag]
  (build-kids (sectionize (nest (classify (vec lines)))) {:tag tag}))

;; ---------------------------------------------------------------------------
;; entry points
;; ---------------------------------------------------------------------------

(defn parse*
  "Compile `src` to {:tree doc :unclosed [{:line :col :delimiter} …]}: the
  @block/document and the opening delimiters with no closing partner,
  each once, at the first character it is left with. The document's blocks
  carry where they were read from as metadata (`::range`, `::targets`,
  `::block-range`); positions count from 0."
  [src]
  (binding [*unclosed*  (atom [])
            *src-lines* (vec (str/split-lines src))]
    (let [{:keys [kids given]} (parse-lines (str/split-lines src) :doc)
          ;; every line that is not blank writes the document or a block in it
          written (keep-indexed (fn [i l] (when-not (str/blank? l) i)) *src-lines*)]
      {:tree        (cond-> (into [:doc] (concat given kids))
                      (seq written)
                      (ranged [(first written) (second (indent-of (nth *src-lines* (first written))))]
                              [(last written) (count (nth *src-lines* (last written)))]))
       :unclosed    (vec (distinct @*unclosed*))})))

(defn parse
  "Compile a medl string into its document."
  [src]
  (:tree (parse* src)))

(defn normalize
  "Merge adjacent string children throughout a document, for content comparison."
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
