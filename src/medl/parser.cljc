;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.parser
  "Compile medl text into its document (spec: @parser, @block).

  Three passes. The line pass classifies every line (@parser/concepts): a block
  line, an attached line or a prose line; fences and bracketed forms that span
  lines are one record. The structure pass nests records by indentation
  (@parser/nest-parent) and groups headings into sections. The block pass joins
  adjacent sibling lines (@parser/join), adds attached lines to their block
  (@parser/attached), makes a line's text its block's head or content
  (@parser/line-marker) and reads text in its environment: prose for running
  text, and medn inside brackets and attachments.

  A block is `[tag & children]`: ids, flags and properties are children
  (`[:id :x]`, `[:wide]`, `[:src \"x\"]`), in the order written.

  `parse` returns the document; `parse*` returns {:tree :diagnostics :unclosed},
  each diagnostic {:line :col :severity :kind :data}, 0-based like LSP positions,
  and each unclosed delimiter {:line :col :delimiter}."
  (:require #?(:clj [clojure.edn :as edn] :cljs [cljs.reader :as edn])
            [clojure.string :as str]
            [clojure.walk :as walk])
  #?(:cljs (:import [goog.string StringBuffer])))

;; ---------------------------------------------------------------------------
;; diagnostics and positions
;; ---------------------------------------------------------------------------

(def ^:private ^:dynamic *diags* nil)

(def ^:private ^:dynamic *unclosed* nil)

(def ^:private ^:dynamic *src-lines* [])

;; Where a block was read from rides on the document as metadata, which leaves
;; its value unchanged: `::range` [[line col] [line col]], its
;; @parser/source-range, on every block, and on an `[:id k]` child (the token
;; that names it); a reference's `::targets`, the range of its target; and a
;; block written in brackets `::block-range`, its own run, which differs from
;; `::range` for an `[:id k]` written out.

(defn- diag!
  "Report a @parser/diagnostic at `[line col]`."
  [[line col] severity kind data]
  (when *diags* (swap! *diags* conj {:line line :col col :severity severity :kind kind :data data})))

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
  as its source, with an `:unreadable` diagnostic (@parser/error-diagnostic)."
  [pos message source]
  (diag! pos :error :unreadable message)
  [:error [:message message] (str/trim (str source))])

(defn- unclosed!
  "Note an opening delimiter with no closing partner (@parser/delim-unclosed).
  It is no diagnostic (@parser/delim-unclosed-silent): it tells a well-formed
  text (@highlight/well-formed) from one that is not."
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

(defn- whitespace?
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

;; Character/isWhitespace and String interop are slow under babashka's
;; interpreter, and these run for every character: ASCII is looked up.
(def ^:private ascii-ws
  "For each ASCII character, by its code, whether it separates tokens: Java's
  whitespace, and `,`."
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

(defn- math-span-end
  "Index after a medn `$…$` opening at `i`: its @parser/closing-partner is the
  next `$` that is not part of an @parser/escape or of a string; nil when there
  is none."
  [^String s i]
  (loop [k (inc i)]
    (when-let [c (char-at s k)]
      (cond (and (= c \\) (ascii-punct? (char-at s (inc k)))) (recur (+ k 2))
            (= c \") (recur (or (string-end s k) (inc k)))
            (= c \$) (inc k)
            :else (recur (inc k))))))

(declare scheme-re trim-url)

(defn- balanced-end
  "Index after the bracket that closes the one at `i`, honouring strings,
  character literals, `;` comments read in medn, code and math spans, and URLs,
  which hold no closing partner (@parser/partner-escaped, @parser/partner-refs);
  nil when it never closes or closes with the wrong bracket. Within an `@[…]`,
  whose items are no medn, a `;` is a character of an item (@parser/ref-bracket);
  `ref?` says the bracket at `i` is the `[` of an `@[`."
  ([s i] (balanced-end s i false))
  ([^String s i ref?]
  (let [n (count s)]
    (loop [j i, stack (), refs ()]
      (when (< j n)
        (let [c (nth s j)]
          (cond
            (= c \") (when-let [e (string-end s j)] (recur e stack refs))
            (and (= c \@) (re-find scheme-re (subs s (inc j))))
            (recur (+ j 1 (count (trim-url (re-find #"^[^\s|\[]*" (subs s (inc j)))))) stack refs)
            (and (= c \@) (= \[ (char-at s (inc j))))
            (recur (+ j 2) (conj stack \]) (conj refs true))
            (= c \\) (recur (+ j 2) stack refs)
            (and (= c \;) (not (first refs))) (recur (or (str/index-of s "\n" j) n) stack refs)
            (= c \`) (recur (or (code-span-end s j) (inc j)) stack refs)
            (and (= c \$) (token-start? s j)) (recur (or (math-span-end s j) (inc j)) stack refs)
            (#{\( \[ \{} c) (recur (inc j) (conj stack ({\( \) \[ \] \{ \}} c))
                                   (conj refs (or (and ref? (= j i)) (boolean (first refs)))))
            (#{\) \] \}} c) (cond (not= c (first stack)) nil
                                  (= 1 (count stack)) (inc j)
                                  :else (recur (inc j) (rest stack) (rest refs)))
            :else (recur (inc j) stack refs))))))))

(defn- skip-ws [^String s i]
  (let [n (count s)]
    (loop [j i]
      (cond (>= j n) j
            (ws? (nth s j)) (recur (inc j))
            ;; `;;` at the start or after whitespace is a medl comment, an item
            ;; (@parser/comment-open); any other `;` is an EDN comment
            (and (= \; (nth s j))
                 (not (and (< (inc j) n) (= \; (nth s (inc j)))
                           (or (zero? j) (whitespace? (nth s (dec j)))))))
            (recur (or (str/index-of s "\n" j) n))
            :else j))))

(defn- form-end
  "Index after the one form starting at `i`, read lexically as EDN; nil when it
  does not end."
  [^String s i]
  (let [n (count s)]
    (when (< i n)
      (let [c (nth s i)]
        (cond
          (#{\( \[ \{} c) (balanced-end s i)
          (= c \") (string-end s i)
          (= c \\) (token-end s (min n (+ i 2)))
          (= c \#) (let [d (when (< (inc i) n) (nth s (inc i)))]
                     (cond
                       ;; `#_` discards the form after it: the form is the next one
                       (= d \_) (when-let [k (form-end s (skip-ws s (+ i 2)))]
                                  (form-end s (skip-ws s k)))
                       (#{\' \?} d) (form-end s (skip-ws s (+ i 2)))
                       (= d \#) (token-end s (+ i 2))
                       ;; `#tag form`, and `#{…}`, `#(…)` and `#"…"`, whose tag is empty
                       :else (form-end s (skip-ws s (token-end s (inc i))))))
          (#{\' \@ \^} c) (form-end s (skip-ws s (inc i)))
          :else (let [e (token-end s i)] (when (> e i) e)))))))

(defn- read-edn [s]
  (edn/read-string {:default tagged-literal} s))

(defn- edn-value?
  "Does `v` print as EDN and read back as an equal value (@block/edn-value)?"
  [v]
  (= v (try (read-edn (pr-str v)) (catch #?(:clj Exception :cljs :default) _ ::unreadable))))

;; ---------------------------------------------------------------------------
;; references (@parser/refs)
;; ---------------------------------------------------------------------------

(def ^:private ref-name-re
  "The characters a reference's name takes (@parser/ref-at)."
  #"^[A-Za-z][A-Za-z0-9/_.:*-]*")
(def ^:private trailing-punct #"[.,;:!?)\]}\"'_*~]+$")

(def ^:private two-slashes
  "What a name with more than one `/` gives (@parser/ref-error,
  @parser/medn-unreadable): a name holds one at most, as an EDN keyword does."
  "a name holds at most one /")

(defn- slashes? [^String s] (when-let [k (str/index-of s "/")] (str/index-of s "/" (inc k))))

(defn- ref-start?
  "Is the `@` at `i` a reference, not part of a word (an e-mail address)? An
  `@[` is read before this is asked (@parser/ref-glued)."
  [^String s i]
  (or (zero? i)
      (let [p (nth s (dec i))]
        (not (or (letter-or-digit? p) (#{\/ \. \_ \-} p))))))

(defn- read-display
  "The display selector at `i`, right after what it displays
  (@parser/ref-display): [display end]. `|word` gives `:word`, keeping sentence
  punctuation outside (@parser/ref-punctuation); `|\"alias\"` gives the string."
  [^String s i]
  (let [after (subs s i)]
    (cond
      (str/starts-with? after "|\"")
      (if-let [e (string-end s (inc i))] [(read-edn (subs s (inc i) e)) e] [nil i])

      :else
      (let [w  (second (re-find #"^\|([^\s\]}{\[(\"|]+)" after))
            w' (some-> w (str/replace trailing-punct ""))]
        (if (seq w') [(keyword w') (+ i 1 (count w'))] [nil i])))))

(defn- with-display
  "Block `b` with `[:display d]` added, when there is a display; throws when it
  does not read back as EDN."
  ([b display] (with-display b display nil))
  ([b display drange]
   (when (and (some? display) (not (edn-value? display)))
     (throw (ex-info "the display does not read back as EDN" {})))
   (cond-> b (some? display) (conj (cond-> [:display display] drange (with-meta {::range drange}))))))

(defn- ref-block
  "`[:ref target]`, with its display, carrying where it was read from."
  [target display rng trng]
  (with-meta (with-display [:ref target] display [(second trng) (second rng)]) {::range rng ::targets [trng]}))

(defn- bare-name
  "The name of a bare `@name` at `i`: the characters a name takes, without a
  trailing run of @parser/ref-punctuation; nil when there is none."
  [^String s i]
  (some-> (re-find ref-name-re (subs s (inc i))) (str/replace trailing-punct "") not-empty))

(defn- read-bare-ref
  "`@name` and its display at `i` → [ref end], or nil (@parser/ref-at). A name
  with more than one `/` is an error block (@parser/ref-error), and so is a
  target that would not read back as EDN, which cannot be made
  (@parser/parse-total)."
  [^String s i pos]
  (when-let [nm (bare-name s i)]
    (let [te (+ i 1 (count nm))
          [display e] (read-display s te)
          t  (keyword nm)]
      (cond
        (slashes? nm)
        [(error-block (pos i) two-slashes (subs s i e)) e]
        (not (edn-value? t))
        [(error-block (pos i) "the target does not read back as EDN" (subs s i e)) e]
        (and (some? display) (not (edn-value? display)))
        [(error-block (pos i) "the display does not read back as EDN" (subs s i e)) e]
        :else
        [(ref-block t display [(pos i) (pos e)] [(pos i) (pos te)]) e]))))

(def ^:private scheme-re
  "A URI scheme and `://`, or `mailto:` (@parser/ref-url)."
  #"^(?:[A-Za-z][A-Za-z0-9+.-]*://|mailto:)")

(defn- trim-url
  "A bare URL without its trailing run of @parser/ref-punctuation, except a `)`
  that closes a `(` within it."
  [^String u]
  (loop [u u]
    (let [c (last u)]
      (cond
        (and (= c \)) (> (count (filter #{\(} u)) (dec (count (filter #{\)} u))))) u
        (re-matches #"[.,;:!?)\]}\"'_*~]" (str c)) (recur (subs u 0 (dec (count u))))
        :else u))))

(defn- link-block
  "`[:link [:href u] u]` with its display, carrying where it was read from."
  [u display rng dstart]
  (with-meta (with-display [:link [:href u] u] display [dstart (second rng)]) {::range rng}))

(defn- read-url
  "`@scheme://…` or `@mailto:…` and its display at `i` → [link end], or nil
  (@parser/ref-url): the URL runs to whitespace, `|` or `[`. A display that
  would not read back as EDN cannot be made: an error block stands in its
  place (@parser/parse-total)."
  [^String s i pos]
  (let [after (subs s (inc i))]
    (when (re-find scheme-re after)
      (let [u (trim-url (re-find #"^[^\s|\[]*" after))
            ue (+ i 1 (count u))
            [display e] (read-display s ue)]
        (if (and (some? display) (not (edn-value? display)))
          [(error-block (pos i) "the display does not read back as EDN" (subs s i e)) e]
          [(link-block u display [(pos i) (pos e)] (pos ue)) e])))))

(defn- read-ref-bracket
  "`@[…]` at `i` (@parser/ref-bracket): [node end]. One item gives the
  reference or the link itself, more a `:refs` group; a display after the `]`
  belongs to what it gives (@parser/ref-display). Its items are separated by
  whitespace alone: no medn, so no comment (@parser/comment-open). Throws
  ex-info on what @parser/ref-error makes an error block."
  [^String s i pos]
  (let [n (count s)
        item-end (fn [k] (loop [k k] (if (and (< k n) (let [ch (nth s k)]
                                                        (not (or (whitespace? ch) (#{\| \]} ch)))))
                                         (recur (inc k)) k)))
        skip-ws  (fn [k] (loop [k k] (if (and (< k n) (ws? (nth s k))) (recur (inc k)) k)))]
    (loop [j (skip-ws (+ i 2)), items []]
      (when (>= j n) (throw (ex-info "unclosed @[" {})))
      (if (= \] (nth s j))
        (let [[display e] (read-display s (inc j))
              node (cond (empty? items) (throw (ex-info "@[…] holds no item" {}))
                         (= 1 (count items)) (first items)
                         (some #(= :link (first %)) items) (throw (ex-info "a URL stands beside another item in @[…]" {}))
                         :else (into [:refs] items))]
          [(with-meta (with-display node display [(pos (inc j)) (pos e)]) (assoc (meta node) ::range [(pos i) (pos e)])) e])
        (let [te   (item-end j)
              item (subs s j te)
              _    (when (empty? item) (throw (ex-info (str "unexpected " (nth s j) " in @[…]") {})))
              [display e] (read-display s te)
              node (cond
                     (re-find scheme-re item) (link-block item display [(pos j) (pos e)] (pos te))
                     (and (re-matches #"[A-Za-z][A-Za-z0-9/_.:*-]*" item) (slashes? item))
                     (throw (ex-info two-slashes {}))
                     (re-matches #"[A-Za-z][A-Za-z0-9/_.:*-]*" item)
                     (let [t (keyword item)]
                       (when-not (edn-value? t) (throw (ex-info "the target does not read back as EDN" {})))
                       (ref-block t display [(pos j) (pos e)] [(pos j) (pos te)]))
                     :else (throw (ex-info (str "@[…] holds " item ", neither a name nor a URL") {})))]
          (recur (skip-ws e) (conj items node)))))))

(def ^:private glued-name-re #"^[A-Za-z][A-Za-z0-9.*+!_?$%&=<>:#/'-]*")

(defn- glued-name
  "The name after a glued `@` at `i` (@parser/ref-glued-report): the characters
  a keyword name takes, without a trailing run of @parser/ref-punctuation."
  [^String s i]
  (some-> (re-find glued-name-re (subs s (inc i))) (str/replace trailing-punct "") not-empty))

;; ---------------------------------------------------------------------------
;; medn (@parser/medn-rules)
;; ---------------------------------------------------------------------------

(defn- block? [x] (and (vector? x) (keyword? (first x))))

(defn- role-of
  "An item's role, by its kind alone (@parser/roles)."
  [v]
  (if (or (string? v) (block? v)) :content :data))

(defn- id-name? [nm]
  (and (re-matches #"[A-Za-z][A-Za-z0-9._*+!?-]*" nm) (not (#{"inst" "uuid"} nm))))

(declare read-block-or-vector read-item)

(defn- read-ref-bracket-or-error
  "`@[…]` at `i`: [node end], an error block in its place when it cannot be
  read (@parser/ref-error); throws when it never closes."
  [^String s i pos]
  (let [e (or (balanced-end s (inc i) true) (throw (ex-info "unclosed @[" {})))]
    (try (read-ref-bracket s i pos)
         (catch #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) ex
           [(error-block (pos i) (or (ex-message ex) (str ex)) (subs s i e)) e]))))

(defn- read-items
  "Items from `i` up to the closing `close`: [[item …] end]."
  [^String s i close pos]
  (loop [j (skip-ws s i), items []]
    (cond
      (>= j (count s)) (throw (ex-info (str "unclosed, expected " close) {}))
      (= close (nth s j)) [items (inc j)]
      :else (let [[item e] (read-item s j pos)]
              (recur (skip-ws s e) (conj items (assoc item :at j :src (subs s j e))))))))

(defn- misplaced
  "A shorthand that stands neither directly in a block nor in an attachment
  (@parser/medn-unreadable)."
  [pos {:keys [at src]}]
  (error-block (pos at) "a shorthand belongs directly in a block or an attachment" src))

(defn- slashed-name?
  "Is the token `t` a keyword or a symbol that holds more than one `/`
  (@parser/medn-unreadable)? Numbers and characters are neither."
  [^String t]
  (boolean (and (re-matches #":?[^0-9\\\"].*" t) (slashes? t))))

(defn- slashed-tokens
  "The keywords and symbols of more than one `/` in the EDN text `s` from `i`
  to `e`, outside strings, characters and comments: [[start token] …]."
  [^String s i e]
  (loop [j i, out []]
    (if (>= j e)
      out
      (let [c (nth s j)]
        (cond
          (= c \") (recur (or (string-end s j) e) out)
          (= c \\) (recur (token-end s (min e (+ j 2))) out)
          (= c \;) (recur (or (str/index-of s "\n" j) e) out)
          (or (ws? c) (terminators c) (#{\# \' \^ \@ \`} c)) (recur (inc j) out)
          :else (let [k (min e (token-end s j)), t (subs s j k)]
                  (recur k (cond-> out (slashed-name? t) (conj [j t])))))))))

(defn- read-edn-checked
  "The EDN text of `s` from `i` to `e`, read by a plain EDN reader, with an
  error block in place of each keyword or symbol of more than one `/`
  (@parser/medn-unreadable, @parser/medn-quote)."
  [^String s i e pos]
  (let [bad (slashed-tokens s i e)]
    (if (empty? bad)
      (read-edn (subs s i e))
      (let [holder (fn [k] (symbol (str "medl__unreadable__" k)))
            text   (loop [[[at t] & more] bad, k 0, from i, sb []]
                     (if at
                       (recur more (inc k) (+ at (count t)) (conj sb (subs s from at) (str (holder k))))
                       (apply str (conj sb (subs s from e)))))
            blocks (into {} (map-indexed (fn [k [at t]] [(holder k) (error-block (pos at) two-slashes t)]) bad))]
        (walk/postwalk #(get blocks % %) (read-edn text))))))

(defn- elements
  "The elements of a vector, list, set or map: a shorthand among them produces
  an `:error` block in its place (@parser/medn-unreadable)."
  [items pos]
  (vec (for [{:keys [role v short] :as it} items
             :when (not= role :discard)]
         (if short (misplaced pos it) v))))

(defn- children-of
  "The children items give a block or an attachment, in the order written:
  every item but a discarded one."
  [items]
  (vec (for [{:keys [role v]} items :when (not= role :discard)] v)))

(defn- read-item
  "One medn item at `i`: [{:role :content|:data|:discard, :v value, :short?} end]."
  [^String s i pos]
  (let [n (count s)
        c (nth s i)
        d (when (< (inc i) n) (nth s (inc i)))]
    (cond
      (= c \") (let [e (or (string-end s i) (throw (ex-info "unclosed string" {})))]
                 [{:role :content :v (read-edn (subs s i e))} e])
      (= c \[) (read-block-or-vector s i pos)
      (= c \() (let [[items e] (read-items s (inc i) \) pos)]
                 [{:role :data :v (apply list (elements items pos))} e])
      (= c \{) (let [[items e] (read-items s (inc i) \} pos)
                     vs (elements items pos)]
                 (when (odd? (count vs)) (throw (ex-info "a map needs a value for every key" {})))
                 [{:role :data :v (apply hash-map vs)} e])
      (= c \#)
      (cond
        (= d \{) (let [[items e] (read-items s (+ i 2) \} pos)]
                   [{:role :data :v (set (elements items pos))} e])
        (= d \_) (let [j (skip-ws s (+ i 2))
                       [_ e] (read-item s j pos)]
                   [{:role :discard} e])
        (= d \#) (let [e (token-end s i)] [{:role :data :v (read-edn (subs s i e))} e])
        :else
        (let [t  (token-end s (inc i))
              nm (subs s (inc i) t)]
          (cond
            (and (seq nm) (not (str/includes? nm "/")) (id-name? nm))
            [{:role :content :short true
              :v (with-meta [:id (keyword nm)] {::range [(pos i) (pos t)]})} t]
            (seq nm)
            (let [e (or (form-end s i) (throw (ex-info (str "#" nm " needs a form") {})))]
              [{:role :data :v (read-edn (subs s i e))} e])
            :else (throw (ex-info "unreadable #" {})))))
      (= c \') (let [j (skip-ws s (inc i))
                     e (or (form-end s j) (throw (ex-info "' needs a form" {})))
                     v (read-edn-checked s j e pos)]
                 [{:role (role-of v) :v v} e])
      ;; a `$` or a backtick run with no closing partner reads as if it were
      ;; no delimiter, as EDN (@parser/delim-unclosed)
      (= c \$)
      (if-let [e (math-span-end s i)]
        [{:role :content :v [:code [:lang :math] (subs s (inc i) (dec e))]} e]
        (let [e (form-end s i)]
          (unclosed! (pos i) "$")
          [{:role :data :v (read-edn (subs s i e))} e]))
      (= c \`) (let [m (run-length s i \`)
                     e (or (code-span-end s i)
                           (do (unclosed! (pos i) (apply str (repeat m \`)))
                               (throw (ex-info "unclosed code span" {}))))]
                 [{:role :content :v [:code (code-body (subs s (+ i m) (- e m)))]} e])
      (= c \@) (if-let [[r e] (or (when (= d \[) (read-ref-bracket-or-error s i pos))
                                  (read-url s i pos)
                                  (read-bare-ref s i pos))]
                 [{:role :content :v r} e]
                 (throw (ex-info "a reference needs a name after @" {})))
      (and (= c \;) (= d \;))
      (let [e (or (str/index-of s "\n" i) n)]
        [{:role :content :v [:comment (str/trim (subs s (+ i 2) e))]} e])
      (#{\) \] \}} c) (throw (ex-info (str "unexpected " c) {}))
      :else (let [e (form-end s i)]
              (when (or (nil? e) (= e i)) (throw (ex-info (str "unreadable " c) {})))
              (if (slashed-name? (subs s i e))
                [{:role :content :v (error-block (pos i) two-slashes (subs s i e))} e]
                [{:role :data :v (read-edn (subs s i e))} e])))))

(defn- read-block-or-vector [^String s i pos]
  (let [[items e] (read-items s (inc i) \] pos)
        [head & more] items]
    (if (and head (= :data (:role head)) (keyword? (:v head)))
      [{:role :content
        :v (with-meta (into [(:v head)] (children-of more))
             (cond-> (if-let [{:keys [at src]} (and (= :id (:v head)) (= 1 (count more))
                                                    (keyword? (:v (first more))) (first more))]
                       ;; an id written out: the keyword that names it (@parser/source-range),
                       ;; and the run that writes the block (@cli/analyze)
                       {::range [(pos at) (pos (+ at (count src)))] ::block-range [(pos i) (pos e)]}
                       {::range [(pos i) (pos e)]})
               ;; a reference written in medn: its target is its keyword
               (= :ref (:v head))
               (assoc ::targets (vec (for [{:keys [role v at src]} more
                                           :when (and (= :data role) (keyword? v))]
                                       [(pos at) (pos (+ at (count src)))])))))}
       e]
      [{:role :data :v (elements items pos)} e])))

(defn- read-medn
  "Read the medn form at `i` of `s`: [value role end]; throws ex-info on a form
  it cannot read."
  [s i pos]
  (let [[{:keys [role v]} e] (read-item s i pos)] [v role e]))

(defn- read-attachment
  "The children of the @parser/attachment `[…]` at `i`, read in medn:
  [kids end text?], `text?` when one of its items is written as a string,
  `$…$`, `` `…` `` or `@…` (@parser/attach-space)."
  [s i pos]
  (let [[items e] (read-items s (inc i) \] pos)]
    [(children-of items) e (boolean (some #(#{\" \$ \` \@} (first (:src %))) items))]))

(defn- error-message [e]
  (or (ex-message e) (str e)))

;; ---------------------------------------------------------------------------
;; comments (@parser/comments)
;; ---------------------------------------------------------------------------

(declare block-bracket? attachment-start?)

(defn- display-quote?
  "Does the `\"` at `i` open a display's string (@parser/ref-display): does the
  `|` before it end a reference, an `@` that follows no letter or digit and
  the name or URL after it, or an `@[…]`?"
  [^String s i]
  (and (= \| (char-at s (dec i)))
       (boolean (re-find #"(?:^|[^\p{L}\p{N}])@(?:[^\s|@\[]+|\[[^\]]*\])$" (subs s 0 (dec i))))))

(defn- comment-start
  "Index of the `;;` opening a comment on line `s`, or nil: at the line start or
  after whitespace, never in @parser/verbatim text: a code span, a `$…$` span,
  a string read in medn (in a block or an attachment) or a display's string."
  [^String s]
  ;; most lines hold no `;;`: they are not scanned
  (when (str/includes? s ";;")
    (let [n (count s)]
      (loop [i 0, code false, math false, in-str false, depth 0]
        (when (< (inc i) n)
          (let [c (nth s i)]
            (cond
              in-str (cond (= c \\) (recur (+ i 2) code math true depth)
                           (= c \") (recur (inc i) code math false depth)
                           :else (recur (inc i) code math true depth))
              code (recur (inc i) (not= c \`) math false depth)
              (= c \`) (recur (inc i) true math false depth)
              (and math (= c \\) (ascii-punct? (nth s (inc i)))) (recur (+ i 2) false true false depth)
              math (recur (inc i) false (not= c \$) false depth)
              (= c \$) (recur (inc i) false true false depth)
              ;; an `@[…]` holds no comment (@parser/comment-open)
              (and (= c \@) (= \[ (nth s (inc i))) (balanced-end s (inc i) true))
              (recur (balanced-end s (inc i) true) false false false depth)
              (and (= c \") (or (pos? depth) (display-quote? s i)))
              (recur (inc i) false false true depth)
              ;; medn starts at a `[` of a block or an attachment, and nests
              (or (and (= c \[) (or (pos? depth) (block-bracket? s i) (attachment-start? s i)))
                  (and (pos? depth) (#{\{ \(} c)))
              (recur (inc i) false false false (inc depth))
              (and (pos? depth) (#{\] \} \)} c)) (recur (inc i) false false false (dec depth))
              (and (= c \;) (= (nth s (inc i)) \;)
                   (or (zero? i) (whitespace? (nth s (dec i)))))
              i
              :else (recur (inc i) false false false depth))))))))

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

(defn- math-close
  "Index of the `$` that closes a `$…$` span of prose opening at `i`: the first
  that is not part of an @parser/escape, read in pairs (@parser/math-escape)."
  [^String s i]
  (loop [k (inc i)]
    (when-let [c (char-at s k)]
      (cond (and (= c \\) (ascii-punct? (char-at s (inc k)))) (recur (+ k 2))
            (= c \$) k
            :else (recur (inc k))))))

(defn- attachment-start?
  "Does the `[` at `i` open a @parser/attachment: is its first item a `#name`,
  a block (a `[` whose first item is a keyword) or an `@`?"
  [^String s i]
  (let [j (skip-ws s (inc i))]
    (boolean (re-find #"^(?:#[A-Za-z]|\[\s*:[^\s\[\]{}()\"]+|@)" (subs s j)))))

(defn- block-bracket?
  "Does the `[` at `i` open a block of @parser/edn-block: is its first item a
  keyword?"
  [^String s i]
  (let [j (loop [j (inc i)] (if (= \space (char-at s j)) (recur (inc j)) j))]
    (boolean (and (= \: (char-at s j)) (char-at s (inc j))
                  (re-matches #"[A-Za-z]" (str (char-at s (inc j))))))))

;; --- delimiter runs (@parser/delimiter-run, @parser/closing-partner) --------

(defn- ref-end
  "Index after the reference or link an `@` at `i` writes, its display
  included, as `inline` reads it but without making it; nil when it writes
  none."
  [^String s i]
  (let [after-display (fn [k] (try (second (read-display s k)) (catch #?(:clj Exception :cljs :default) _ k)))]
    (cond
      (= \[ (char-at s (inc i))) (some-> (balanced-end s (inc i) true) after-display)
      (not (ref-start? s i)) nil
      (re-find scheme-re (subs s (inc i)))
      (after-display (+ i 1 (count (trim-url (re-find #"^[^\s|\[]*" (subs s (inc i)))))))
      :else (when-let [nm (bare-name s i)] (after-display (+ i 1 (count nm)))))))

(defn- unit-end
  "Index after the part of prose starting at `i` that is read whole, so that
  no closing partner lies inside it (@parser/closing-partner): a comment or
  attached-line marker, an @parser/escape, a code or math span, a block, an
  attachment, a reference or a link. The delimiter of a span or bracket with no
  partner is text, and ends there. nil when `i` starts none of them."
  [^String s i]
  (case (nth s i)
    \u0001 (inc (str/index-of s "\u0002" i))
    \u0003 (inc (str/index-of s "\u0004" i))
    \\ (when (ascii-punct? (char-at s (inc i))) (+ i 2))
    \` (or (code-span-end s i) (+ i (run-length s i \`)))
    \$ (if-let [k (math-close s i)] (inc k) (inc i))
    \[ (when (or (block-bracket? s i) (attachment-start? s i)) (or (balanced-end s i) (inc i)))
    \@ (or (ref-end s i) (when (= \[ (char-at s (inc i))) (+ i 2)))
    nil))

(def ^:private run-tags
  "The block each delimiter of @parser/inline-notations a run can write gives,
  by its character and width."
  {[\* 2] :b [\_ 2] :b [\~ 2] :s [\* 1] :i [\_ 1] :i})

(defn- pair-width
  "The longest delimiter of @parser/inline-notations that two runs of `c`,
  holding `a` and `b` characters, both still hold; nil when there is none."
  [c a b]
  (first (filter #(and (<= % a) (<= % b) (run-tags [c %])) [2 1])))

(defn- run-flanks
  "[can-open can-close] of the @parser/delimiter-run of `len` characters at
  `i`: it opens before a character other than whitespace and closes after one;
  a run of `_` between two letters or digits does neither."
  [^String s i len]
  (let [prv (char-at s (dec i))
        nxt (char-at s (+ i len))
        word? #(and % (letter-or-digit? %))]
    (if (and (= \_ (nth s i)) (word? prv) (word? nxt))
      [false false]
      [(boolean (and nxt (not (whitespace? nxt))))
       (boolean (and prv (not (whitespace? prv))))])))

(defn- delimiter-pairs
  "How the delimiter runs of prose `s` pair (@parser/closing-partner):
  {:pairs {open-start {:oe :cs :ce :tag}} :unclosed {start chars}}, indices
  into `s`. A run that can close pairs with the innermost open run of its
  character, from the inside out, by the longest delimiter both still hold,
  then on outward; runs opened inside a pair that closes are left unclosed.
  What a run has left it opens with, if it can open. :unclosed holds, at its
  first character, what each run that opened is left with, when that writes a
  delimiter (@parser/delim-unclosed)."
  [^String s]
  (let [n        (count s)
        writes?  (fn [{:keys [ch len]}] (pair-width ch len len))
        left     (fn [unclosed runs]
                   (into unclosed (for [o runs :when (writes? o)]
                                    [(:pos o) (subs s (:pos o) (+ (:pos o) (:len o)))])))
        innermost (fn [stack c] (last (keep-indexed #(when (= c (:ch %2)) %1) stack)))]
    (loop [i 0, stack [], pairs {}, unclosed {}]
      (if (>= i n)
        {:pairs pairs :unclosed (left unclosed stack)}
        (if-let [e (unit-end s i)]
          (recur e stack pairs unclosed)
          (let [c (nth s i)]
            (if-not (#{\* \_ \~} c)
              (recur (inc i) stack pairs unclosed)
              (let [len (run-length s i c)
                    [open? close?] (run-flanks s i len)
                    [stack pairs unclosed cpos rem]
                    (loop [stack stack, pairs pairs, unclosed unclosed, cpos i, rem len]
                      (let [k (when close? (innermost stack c))
                            o (when k (stack k))
                            w (when (and o (pos? rem)) (pair-width c (:len o) rem))]
                        (if-not w
                          [stack pairs unclosed cpos rem]
                          (let [oe (+ (:pos o) (:len o))
                                o' (update o :len - w)]
                            (recur (cond-> (subvec stack 0 k) (pos? (:len o')) (conj o'))
                                   (assoc pairs (- oe w) {:oe oe :cs cpos :ce (+ cpos w) :tag (run-tags [c w])})
                                   (left unclosed (subvec stack (inc k)))
                                   (+ cpos w) (- rem w))))))]
                (recur (+ i len)
                       (cond-> stack (and open? (pos? rem)) (conj {:pos cpos :len rem :ch c}))
                       pairs unclosed)))))))))

(defn- fence-open?
  "Does line text `t` open a fence (@parser/fence): three backticks, a language
  holding no space, backtick or bracket, and an optional attachment, alone?"
  [^String t]
  ;; anchored: ClojureScript's re-matches takes the first match and checks that
  ;; it spans `t`, which the lazy group alone would not make it do
  (when-let [[_ _ r] (re-matches #"^```([^\s`\[]*)[ \t]*(.*?)[ \t]*$" t)]
    ;; an attachment is balanced from its `[` (balanced-end) and opens like one
    (or (empty? r) (and (attachment-start? r 0) (= (count r) (balanced-end r 0))))))

(defn- attached
  "A placeholder, among prose children, for the children an attachment gives
  the block it is written in (@parser/attach-enclosing); `text?` when the
  whitespace before it was kept (@parser/attach-space)."
  ([kids] {::attached kids})
  ([kids at text?] {::attached kids ::at at ::text text?}))

(defn- attached? [x] (and (map? x) (contains? x ::attached)))

(defn- splice
  "Prose children with each attachment's children in its place: the block it is
  written in takes them at their position."
  [kids]
  (vec (mapcat #(if (attached? %) (::attached %) [%]) kids)))

(declare inline)

(def ^:private prose-special
  "The characters a branch of `inline` other than plain text may start at."
  #"[\u0001\u0003\\`$*_~\[@]")

(defn- sb-length [sb]
  #?(:clj (.length ^StringBuilder sb) :cljs (.getLength ^StringBuffer sb)))

(defn- flush-text [sb out]
  (if (pos? (sb-length sb))
    (let [t #?(:clj (.toString ^StringBuilder sb) :cljs (.toString sb))] #?(:clj (.setLength ^StringBuilder sb 0) :cljs (.clear ^StringBuffer sb)) (conj out t))
    out))

(defn- drop-trailing-space
  "Before an attachment is taken out, the whitespace that led to it goes too."
  [sb out]
  (if (pos? (sb-length sb))
    (let [t (str/trimr #?(:clj (.toString ^StringBuilder sb) :cljs (.toString sb)))] #?(:clj (doto ^StringBuilder sb (.setLength 0) (.append t)) :cljs (.set ^StringBuffer sb t)) out)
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

(declare indent-of)

(defn- starts-line?
  "Is `[line col]` the first character of its @parser/line that is not
  whitespace?"
  [[line col]]
  (= col (second (indent-of (nth *src-lines* line "")))))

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
  (cond-> b (::range (meta b)) (vary-meta assoc-in [::range 1] end)))

(defn- inline
  "Read prose `s` (@parser/prose): its children, with a placeholder for the
  children of each attachment that is not glued to an inline block
  (`attached`). `comments` are the comment texts `s` holds as \\u0001k\\u0002
  markers, `attachments` the children of attached lines it holds as
  \\u0003k\\u0004 markers. `pos` maps an index of `s` to [line col]."
  ([s pos] (inline s pos [] []))
  ([^String s pos comments attachments]
   (let [{:keys [pairs unclosed]} (delimiter-pairs s)]
     (inline s pos comments attachments pairs unclosed 0)))
  ;; `pairs` and `unclosed` are those of the prose `s` is part of, at offset `off`
  ([^String s pos comments attachments pairs unclosed off]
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
             ;; a comment marker left by the line pass (@parser/comment-place)
             (= c \u0001)
             (let [k (str/index-of s "\u0002" i)]
               (recur (inc k) (conj (flush-text sb out) [:comment (nth comments (parse-long (subs s (inc i) k)))]) -1))

             ;; an attached line's children, at its position (@parser/attached)
             (= c \u0003)
             (let [k (str/index-of s "\u0004" i)]
               (recur (inc k) (conj (flush-text sb out) (attached (nth attachments (parse-long (subs s (inc i) k))))) -1))

             ;; an escape: the character alone, as text (@parser/edn-escape)
             (and (= c \\) (ascii-punct? (char-at s (inc i))))
             (do (.append sb (char-at s (inc i))) (recur (+ i 2) out glue))

             (= c \`)
             (if-let [e (code-span-end s i)]
               (let [m    (run-length s i \`)
                     [out e] (emit [:code (code-body (subs s (+ i m) (- e m)))] e)]
                 (recur e out e))
               (let [m (run-length s i \`)]
                 (unclosed! (pos i) (apply str (repeat m \`)))
                 (.append sb (subs s i (+ i m)))
                 (recur (+ i m) out glue)))

             (= c \$)
             (if-let [k (math-close s i)]
               (let [[out e] (emit [:code [:lang :math] (subs s (inc i) k)] (inc k))]
                 (recur e out e))
               (do (unclosed! (pos i) "$")
                   (.append sb c)
                   (recur (inc i) out glue)))

             ;; a delimiter run's characters: a pair, what a run that opened is
             ;; left with (@parser/delim-unclosed), or text (@parser/closing-partner)
             (#{\* \_ \~} c)
             (if-let [{:keys [oe cs ce tag]} (get pairs (+ off i))]
               (let [lo    (- oe off)
                     inner (inline (subs s lo (- cs off)) (shift-pos pos lo) comments attachments pairs unclosed oe)
                     [out e] (emit (into [tag] (splice inner)) (- ce off))]
                 (recur e out e))
               (if-let [d (get unclosed (+ off i))]
                 (do (unclosed! (pos i) d)
                     (.append sb ^String d)
                     (recur (+ i (count d)) out glue))
                 (do (.append sb c) (recur (inc i) out glue))))

             (= c \[)
             (cond
               ;; a block, read in medn (@parser/edn-block)
               (block-bracket? s i)
               (if-let [e (balanced-end s i)]
                 (let [node (try (first (read-medn s i pos))
                                 (catch #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) ex
                                   (error-block (pos i) (error-message ex) (subs s i e)))
                                 (catch #?(:clj Exception :cljs :default) ex
                                   (error-block (pos i) (error-message ex) (subs s i e))))
                       [out e] (emit node e)]
                   (recur e out e))
                 (do (when-not (starts-line? (pos i)) (unclosed! (pos i) "["))
                     (.append sb c) (recur (inc i) out glue)))

               ;; an attachment (@parser/attachment)
               (attachment-start? s i)
               (if-let [e (balanced-end s i)]
                 (let [res (try (let [[kids _ text?] (read-attachment s i pos)] {:kids kids :text? text?})
                                (catch #?(:clj Exception :cljs :default) ex {:error (error-message ex)}))]
                   (cond
                     (:error res)
                     (let [[out e'] (emit (error-block (pos i) (:error res) (subs s i e)) e)]
                       (recur e' out e'))
                     ;; glued to the inline block before it (@parser/attach-glued)
                     (and (= glue i) (block? (peek out)))
                     (recur e (conj (pop out) (widen (with-meta (into (peek out) (:kids res)) (meta (peek out))) (pos e))) e)
                     ;; the whitespace before it stays when it holds text (@parser/attach-space)
                     :else
                     (let [out (flush-text sb (if (:text? res) out (drop-trailing-space sb out)))]
                       (recur e (conj out (attached (:kids res) i (:text? res))) -1))))
                 (do (when-not (starts-line? (pos i)) (unclosed! (pos i) "["))
                     (.append sb c) (recur (inc i) out glue)))

               ;; any other bracket stays text (@parser/edn-text)
               :else (do (.append sb c) (recur (inc i) out glue)))

             ;; a reference or link written `@[…]` (@parser/ref-bracket)
             (and (= c \@) (= \[ (char-at s (inc i))))
             (if (balanced-end s (inc i) true)
               (let [[node e] (read-ref-bracket-or-error s i pos)
                     [out e] (emit node e)]
                 (recur e out e))
               (do (unclosed! (pos i) "@[")
                   (.append sb "@[")
                   (recur (+ i 2) out glue)))

             ;; a link (@parser/ref-url) or a bare reference (@parser/ref-at), each
             ;; read once: reading reports what cannot be made
             (= c \@)
             (if (ref-start? s i)
               (if-let [[node e] (or (read-url s i pos) (read-bare-ref s i pos))]
                 (let [[out e] (emit node e)]
                   (recur e out e))
                 (do (.append sb c) (recur (inc i) out glue)))
               ;; a glued `@name` stays text, and is reported (@parser/ref-glued-report)
               (do (when-let [nm (glued-name s i)] (diag! (pos i) :info :glued nm))
                   (.append sb c)
                   (recur (inc i) out glue)))

             ;; text up to the next character a branch above may take, at once
             :else (let [e #?(:clj (if (.find special (int (inc i))) (.start special) n)
                              :cljs (do (set! (.-lastIndex special) (inc i))
                                        (if-let [m (.exec special s)] (.-index m) n)))]
                     #?(:clj (.append ^StringBuilder sb s (int i) (int e)) :cljs (.append sb (subs s i e)))
                     (recur e out glue)))))))))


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

(defn- extend-form
  "Join lines from `i` until the bracket opening at column `c0` of line `i`
  closes: [text end-index last-line], or nil when it never closes."
  [lines i c0]
  (let [n (count lines)]
    (loop [j i, text (subs (nth lines i) c0)]
      (if-let [e (balanced-end text 0)]
        [text e j]
        (when (< (inc j) n)
          (recur (inc j) (str text "\n" (nth lines (inc j)))))))))

(defn- bars
  "The indices of the `|` of `t` that are not part of an @parser/escape, read
  from left to right."
  [^String t]
  (let [n (count t)]
    (loop [j 0, out []]
      (cond
        (>= j n) out
        (and (= \\ (nth t j)) (ascii-punct? (char-at t (inc j)))) (recur (+ j 2) out)
        (= \| (nth t j)) (recur (inc j) (conj out j))
        :else (recur (inc j) out)))))

(defn- table-row?
  "A @parser/table-row: starts with `|` and ends with a `|` that is not part
  of an escape."
  [^String t]
  (and (str/starts-with? t "|") (> (count t) 1) (= (dec (count t)) (peek (bars t)))))

(defn- row-cells
  "The cells of a table row: the texts between consecutive bars (@parser/table-row)."
  [^String t]
  (vec (for [[a b] (partition 2 1 (bars t))] [(inc a) (subs t (inc a) b)])))

(defn- classify
  "Records for `lines`: the kind of each line, with what it carries.
  Multi-line records (fences, `$$`, forms, attachments) consume their lines."
  [lines]
  (let [n (count lines)]
    (loop [i 0, out []]
      (if (>= i n)
        out
        (let [l (nth lines i)
              [indent c0] (indent-of l)
              t   (subs l c0)
              ;; what a marker reads: the line without the whitespace that ends
              ;; it (@parser/line-end); a quote's and a prose line's text keep it
              ;; until it is known whether it is verbatim
              tt  (str/trimr t)
              rec {:indent indent :line i :col c0}]
          (cond
            (str/blank? l) (recur (inc i) (conj out {:kind :blank :line i}))

            ;; a fence: three backticks and a language, or `$$` alone (@parser/fence)
            (or (fence-open? t) (= "$$" (str/trimr t)))
            (let [math? (str/starts-with? t "$$")
                  delim (if math? "$$" "```")
                  info  (if math? "" (str/trim (subs t 3)))
                  brace (str/index-of info "[")
                  lang  (if math? "math" (str/trim (if brace (subs info 0 brace) info)))
                  closes? (fn [l] (= delim (str/trim l)))
                  close (or (some #(when (closes? (nth lines %)) %) (range (inc i) n)) n)
                  strip (fn [bl] (let [[_ k] (indent-of bl)] (subs bl (min k c0))))
                  body  (str/join "\n" (map strip (subvec lines (inc i) (min close n))))]
              (recur (inc close)
                     (conj out (assoc rec :kind :fence :lang (when (seq lang) (keyword lang))
                                      :lang-src (when-not math? lang) :lang-off (when-not math? (- (count (subs t 3)) (count (str/triml (subs t 3)))))
                                      :info (when brace (subs info brace)) :info-col (when brace (+ c0 3 (str/index-of (subs t 3) "[")))
                                      :body body :last close))))

            ;; `#` characters, and whitespace or the end of the line (@parser/markers)
            (re-matches #"(#+)(?:\s+.*)?" tt)
            (let [[_ hashes title] (re-matches #"(#+)(?:\s+(.*))?" tt)
                  [title note] (split-comment (or title ""))]
              (recur (inc i) (conj out (assoc rec :kind :heading :level (count hashes) :text title
                                              :text-col (+ c0 (- (count tt) (count (str/triml (subs tt (count hashes))))))
                                              :comment note))))

            (str/starts-with? t ";;")
            (recur (inc i) (conj out (assoc rec :kind :comment :text (str/trim (subs t 2)))))

            ;; a balanced attachment alone is an attached line (@parser/attached-line)
            (and (str/starts-with? t "[") (attachment-start? t 0) (extend-form lines i c0)
                 (let [[text e] (extend-form lines i c0)]
                   (str/blank? (first (split-comment (subs text e))))))
            (let [[text e j] (extend-form lines i c0)
                  pos (text-pos text [i c0])
                  res (try {:kids (first (read-attachment text 0 pos))}
                           (catch #?(:clj Exception :cljs :default) ex {:error (error-message ex)}))
                  note (second (split-comment (subs text e)))]
              (recur (inc j)
                     (cond-> (conj out (if (:kids res)
                                         (assoc rec :kind :attach :kids-of (:kids res) :last j)
                                         (assoc rec :kind :error :message (:error res) :source (subs text 0 e)
                                                :at (pos 0) :last j)))
                       note (conj (assoc rec :kind :comment :text note :line j)))))

            ;; a bracketed block: alone on its line(s), or an opener
            (re-find #"^\[\s*:[A-Za-z]" t)
            (if-let [[text e j] (extend-form lines i c0)]
              (let [[trail note] (split-comment (subs text e))
                    pos  (text-pos text [i c0])
                    read (try {:v (first (read-medn text 0 pos))}
                              (catch #?(:clj Exception :cljs :default) ex {:error (error-message ex)}))]
                (cond
                  (:error read)
                  (recur (inc j) (conj out (assoc rec :kind :error :message (:error read) :source (subs text 0 e)
                                                  :at (pos 0) :last j)))
                  ;; the pattern above makes every form read here a block
                  (str/blank? trail)
                  (recur (inc j) (conj out (assoc rec :kind :form :form (:v read) :comment note :last j)))
                  ;; text after the block on the line where it closes: an opener
                  ;; (@parser/opener)
                  :else
                  (let [[tl tc] ((text-pos text [i c0]) (+ e (- (count trail) (count (str/triml trail)))))]
                    (recur (inc j) (conj out (assoc rec :kind :opener :form (:v read) :comment note
                                                    :text (str/trim trail) :text-line tl :text-col tc
                                                    :last j))))))
              (recur (inc i) (conj out (assoc rec :kind :error :message "unclosed bracket" :source t))))

            (re-matches #"([-*]|\d+\.)\s+.*" tt)
            (let [[_ _ num body] (re-matches #"([-*]|(\d+)\.)\s+(.*)" tt)
                  [body note] (split-comment body)
                  [_ box after] (re-matches #"\[([ xX])\](?:\s+(.*)|$)" body)
                  text (if box (or after "") body)
                  lead (count (re-find #"^(?:[-*]|\d+\.)\s+" tt))]
              (recur (inc i) (conj out (assoc rec :kind :item :ordered (some? num)
                                              :start (some-> num parse-long)
                                              :status (when box (if (= box " ") :open :closed))
                                              :box-col (when box (+ c0 lead))
                                              :text text
                                              :text-col (+ c0 lead (if box (- (count body) (count text)) 0))
                                              :comment note))))

            (table-row? (first (split-comment tt)))
            (let [[rt note] (split-comment tt)
                  cells (row-cells rt)]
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

(def ^:private ^:dynamic *map-pos*
  "[line col] in a quote's text → [line col] in the source."
  identity)

(defn- at [line col] (*map-pos* [line col]))

(defn- line-pos [rec text-col] (fn [i] (at (or (:text-line rec) (:line rec)) (+ text-col i))))

(def ^:private join-tag {:prose :p :item :list :quote :quote :row :table})

(declare build-kids parse-lines node-range)

(defn- with-node
  "The open join `g`, having taken the line node `nd`."
  [g nd]
  (update g :nodes (fnil conj []) nd))

(defn- group-range
  "The @parser/source-range of the lines `nodes` join into one block."
  [nodes]
  [(first (node-range (first nodes))) (second (node-range (last nodes)))])

(defn- head-block
  "What a line's text gives the block it opens when the text is its head
  (@parser/line-marker): [head after], `head` the `[:h …]` holding the line's
  comment at its position (@parser/comment-place), or the comment alone when
  the line has no text, and `after` the children of the attachments in the
  text, which follow the head (@parser/attach-enclosing)."
  [rec]
  (let [pos   (line-pos rec (:text-col rec))
        kids  (if (seq (:text rec)) (inline (:text rec) pos) [])
        after (vec (mapcat ::attached (filter attached? kids)))
        ;; an attachment's children leave the head, and the whitespace before
        ;; it goes with them (@parser/attach-space)
        text  (tidy (reduce (fn [acc k]
                              (cond (not (attached? k)) (conj acc k)
                                    (and (::text k) (string? (peek acc))) (conj (pop acc) (str/trimr (peek acc)))
                                    :else acc))
                            [] kids))
        note  (when (:comment rec) [:comment (:comment rec)])
        ;; the head runs to its last character: a comment, which runs to the
        ;; end of the line, or else the text before the attachments that end it
        trail (::at (last (take-while attached? (reverse kids))))
        end   (if note
                (let [[l] (pos 0)] [l (count (nth *src-lines* l ""))])
                (pos (count (str/trimr (subs (:text rec) 0 (or trail (count (:text rec))))))))]
    [(cond (seq text) [(with-meta (into [:h] (cond-> text note (conj note)))
                         {::range [(pos 0) end]})]
           note       [note]
           :else      [])
     after]))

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

(defn- item-block [rec]
  (let [kids   (splice (inline (:text rec) (line-pos rec (:text-col rec))))
        marker (if (:status rec)
                 (let [p (line-pos rec (:box-col rec))] [(ranged [:status (:status rec)] (p 0) (p 3))])
                 [])
        kids   (cond-> kids (:comment rec) (conj [:comment (:comment rec)]))]
    (ranged (finish :item marker kids (build-kids (:kids rec) {:tag :item}))
            (first (node-range rec)) (second (node-range rec)))))

(defn- row-block
  "A table row; `sep`, the separator row after it when it is a header, writes
  its `[:header]`, so the row's range runs to the end of that line."
  [rec sep]
  (let [cells (for [[k text] (:cells rec)
                    :let [t   (str/trim text)
                          pos (line-pos rec (+ (:col rec) k (- (count text) (count (str/triml text)))))]]
                (ranged (into [:cell] (splice (inline t pos))) (pos 0) (pos (count t))))]
    (ranged (finish :row (if sep [(apply ranged [:header] (node-range sep))] []) (cond-> (vec cells) (:comment rec) (conj [:comment (:comment rec)]))
                    (build-kids (:kids rec) {:tag :row}))
            (first (node-range rec)) (second (node-range (or sep rec))))))

(defn- held-runs
  "[start end] of each part of prose `s` read whole (`unit-end`): a code or
  math span, a block, an attachment or what an `@` reads, where whitespace is
  kept as written (@parser/verbatim, @parser/line-end)."
  [^String s]
  (let [n (count s)]
    (loop [i 0, out []]
      (if (>= i n)
        out
        (let [e (unit-end s i)]
          (if (and e (> e (inc i)))
            (recur e (conj out [i e]))
            (recur (inc i) out)))))))

(defn- drop-line-ends
  "`segs` with the whitespace that ends each prose line dropped, unless the
  text joined as `prose-joined` joins it holds it in a part read whole
  (@parser/line-end)."
  [segs]
  (let [ends (reduce (fn [[at out] {:keys [text comment attach]}]
                       (let [at (cond-> at (and (pos? at) (not comment) (not attach)) inc)
                             w  (cond comment 3 attach 3 :else (count text))]
                         [(+ at w) (conj out (when-not (or comment attach) (+ at w)))]))
                     [0 []] segs)
        joined (str/join (map (fn [{:keys [text comment attach]} i]
                                (cond comment "\u0001x\u0002" attach "\u0003x\u0004"
                                      :else (str (when (pos? i) " ") text)))
                              segs (range)))
        runs (held-runs joined)]
    (mapv (fn [seg end]
            (if (and end (not (some (fn [[a b]] (and (<= a (dec end)) (< (dec end) b))) runs)))
              (update seg :text str/trimr)
              seg))
          segs (second ends))))

(defn- prose-joined
  "The text of a run of prose lines, joined with a space, comments and attached
  lines as markers: [text pos comments attachments]."
  [segs]
  (loop [segs (drop-line-ends segs), sb #?(:clj (StringBuilder.) :cljs (StringBuffer.)), spans [], comments [], atts []]
    (if-let [{:keys [text rec comment attach]} (first segs)]
      (cond
        comment (do (.append sb (str "\u0001" (count comments) "\u0002"))
                    (recur (rest segs) sb spans (conj comments comment) atts))
        attach  (do (.append sb (str "\u0003" (count atts) "\u0004"))
                    (recur (rest segs) sb spans comments (conj atts attach)))
        :else   (do (when (pos? (sb-length sb)) (.append sb " "))
                    (let [start (sb-length sb)]
                      (.append sb text)
                      (recur (rest segs) sb (conj spans [start rec]) comments atts))))
      [(.toString sb)
       (fn [i]
         (if-let [[start rec] (last (filter #(<= (first %) i) spans))]
           (at (:line rec) (+ (:col rec) (- i start)))
           (at 0 0)))
       comments atts])))

(defn- close-group
  "Realize the open join `g`: its block, or, when it joins into its parent
  (@parser/join-parent), its children and the children its join gives the
  parent: {:kids [...] :given [...]}."
  [g]
  (case (:type g)
    :prose (let [[text pos comments atts] (prose-joined (:segs g))
                 kids (concat (splice (inline text pos comments atts)) (:after g))]
             (if (:into g)
               {:kids (vec kids)}
               {:kids [(apply ranged (into [:p] kids) (group-range (:nodes g)))]}))
    :item  (let [given (cond-> [] (:ordered g) (conj [:ordered])
                         (and (:ordered g) (not= 1 (:start g 1))) (conj [:start (:start g)]))]
             (if (:into g)
               {:kids (:items g) :given given}
               {:kids [(apply ranged (into [:list] (concat given (:items g))) (group-range (:nodes g)))]}))
    :quote (let [qlines (:lines g)
                 body   (str/join "\n" (map :text qlines))
                 res    (binding [*map-pos* (let [outer *map-pos*]
                                              (fn [[l c]] (let [{:keys [line col]} (nth qlines (min l (dec (count qlines))))]
                                                            (outer [line (+ col c)]))))]
                          (parse-lines (str/split-lines body) :quote))
                 kids   (concat (:kids res) (:after g))]
             (if (:into g)
               {:kids (vec kids) :given (:given res)}
               {:kids [(apply ranged (into [:quote] (concat (:given res) kids)) (group-range (:nodes g)))]}))
    :row   (let [rows (loop [rs (:rows g), out []]
                        ;; the row before a separator row is a header (@parser/table-rows),
                        ;; past the attached lines between them, which are no rows
                        (if-let [r (first rs)]
                          (cond
                            (:sep r) (recur (rest rs) out)
                            (map? r) (recur (rest rs) (conj out (row-block (:rec r) (:sep (first (filter map? (rest rs)))))))
                            :else (recur (rest rs) (into out r)))
                          out))]
             (if (:into g)
               {:kids rows}
               {:kids [(apply ranged (into [:table] rows) (group-range (:nodes g)))]}))))

(defn- attach-to-group
  "Add an attached line to the block the open join `g` makes, at its position
  (@parser/attached): a comment joins a quote's text as a line of it."
  [g nd]
  (let [g (with-node g nd)]
  (if (= :attach (:kind nd))
    (case (:type g)
      :prose (update g :segs conj {:attach (:kids-of nd)})
      :quote (update g :after into (:kids-of nd))
      :item  (update g :items into (:kids-of nd))
      :row   (update g :rows conj (:kids-of nd)))
    (let [c [:comment (:text nd)]]
      (case (:type g)
        :prose (update g :segs conj {:comment (:text nd)})
        :quote (update g :lines conj {:text (str ";; " (:text nd)) :line (:line nd) :col (:col nd)})
        :item  (update g :items conj c)
        :row   (update g :rows conj [c]))))))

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
  "The blocks a block line makes, with its kids."
  [nd]
  (case (:kind nd)
    :heading (let [[lead after] (head-block nd)]
               [(ranged (finish :sec [] (concat lead after) (build-kids (:kids nd) {:tag :sec}))
                        (first (node-range nd)) (second (node-range nd)))])
    :opener  (let [form (:form nd)
                   tag  (first form)
                   [lead after] (head-block nd)]
               [(with-meta (finish tag (vec (rest form)) (concat lead after) (build-kids (:kids nd) {:tag tag :block-line true}))
                  (assoc (meta form) ::range (node-range nd)))])
    :form    (let [form (:form nd)]
               (if (block? form)
                 [(with-meta (finish (first form) (vec (cond-> (vec (rest form)) (:comment nd) (conj [:comment (:comment nd)])))
                                     [] (build-kids (:kids nd) {:tag (first form) :block-line true}))
                    (assoc (meta form) ::range (node-range nd)))]
                 (into [form] (:kids (build-kids (:kids nd) {:tag :doc})))))
    :fence   (let [info (when-let [info (:info nd)]
                          (let [pos (fn [i] (at (:line nd) (+ (:info-col nd) i)))]
                            (try (first (read-attachment info 0 pos))
                                 (catch #?(:clj clojure.lang.ExceptionInfo :cljs ExceptionInfo) ex
                                   [(error-block (pos 0) (error-message ex) info)])
                                 (catch #?(:clj Exception :cljs :default) ex [(error-block (pos 0) (error-message ex) info)]))))]
               ;; its child lines are its children (@parser/nest-parent), except
               ;; that a comment follows it as its sibling (@parser/attached)
               (let [{notes true owned false} (group-by #(= :comment (:kind %)) (:kids nd))
                     kids   (:kids (build-kids owned {:tag :code-block}))
                     [start] (node-range nd)
                     end    (second (node-range (assoc nd :kids owned)))]
                 (into [(ranged
                         (into [:code-block]
                               (concat (when-let [k (:lang nd)]
                                         [(if (edn-value? k)
                                            (if-let [src (:lang-src nd)]
                                              (let [p (line-pos nd (+ (:col nd) 3 (:lang-off nd)))]
                                                (ranged [:lang k] (p 0) (p (count src))))
                                              [:lang k])
                                            (error-block (at (:line nd) (+ (:col nd) 3)) "the language does not read back as EDN" (name k)))])
                                       info [(:body nd)] kids))
                         start end)]
                       (:kids (build-kids notes {:tag :doc})))))
    :error   (into [(error-block (or (:at nd) (at (:line nd) (:col nd))) (:message nd) (:source nd))]
                   (:kids (build-kids (:kids nd) {:tag :doc})))))

(defn- build-kids
  "The blocks of sibling nodes under a parent `{:tag t :block-line b}`:
  {:kids [...] :given [...]}, `given` the children its joins give the parent."
  [nodes {:keys [tag block-line]}]
  (loop [nodes (seq nodes), out [], g nil, prev nil, given []]
    (let [close (fn [out g]
                  (if g
                    (let [r (close-group g)] [(into out (:kids r)) (:given r)])
                    [out nil]))]
      (if-let [nd (first nodes)]
        (let [gap  (:gap nd)
              kind (:kind nd)
              [out g prev given] (if (and gap g)
                                   (let [[out a] (close out g)] [out nil nil (into given a)])
                                   [out g (if gap nil prev) given])]
          (case kind
            (:comment :attach)
            (let [kids (if (= kind :attach) (:kids-of nd) [[:comment (:text nd)]])
                  ;; the block the nearest previous sibling that is no attached
                  ;; line is: the last one out, past the comments that left a
                  ;; code block to follow it (@parser/attached)
                  ti   (when (= prev :block)
                         (last (keep-indexed (fn [i b] (when-not (::left (meta b)) i)) out)))
                  tb   (when ti (nth out ti))
                  [out g]
                  (cond
                    (= prev :group) [out (attach-to-group g nd)]
                    (and (block? tb) (= kind :comment) (= :code-block (first tb)))
                    [(conj out (with-meta [:comment (:text nd)] {::left true})) g]
                    (block? tb)
                    [(assoc out ti (widen (with-meta (into tb kids) (meta tb)) (second (node-range nd)))) g]
                    ;; else to the parent's block, at its position
                    :else [(into out kids) g])
                  more (:kids (build-kids (:kids nd) {:tag tag}))]
              (recur (next nodes) (into out more) g prev given))

            (:prose :item :quote :row)
            (let [jt     (join-tag kind)
                  same?  (and g (= (:type g) kind) (or (not= kind :item) (= (:ordered g) (:ordered nd))))
                  [out g given] (if (and g (not same?))
                                  (let [[out a] (close out g)] [out nil (into given a)])
                                  [out g given])
                  into?  (and block-line (= tag jt))
                  g      (or g (cond-> {:type kind :into into?}
                                 (= kind :prose) (assoc :segs [] :after [])
                                 (= kind :item)  (assoc :items [] :ordered (:ordered nd) :start (:start nd))
                                 (= kind :quote) (assoc :lines [] :after [])
                                 (= kind :row)   (assoc :rows [])))
                  g      (with-node g nd)
                  kids   (:kids nd)]
              (case kind
                :prose (let [g (update g :segs conj {:text (:text nd) :rec nd})
                             g (cond-> g (:comment nd) (update :segs conj {:comment (:comment nd)}))]
                         (if (seq kids)
                           ;; a child of the joined block ends the join (@parser/join-break)
                           (let [r (build-kids kids {:tag :p})
                                 g (update g :after into (:kids r))
                                 [out a] (close out g)]
                             (recur (next nodes) out nil (if (:into g) prev :block) (into given a)))
                           (recur (next nodes) out g :group given)))
                :quote (let [g (update g :lines conj {:text (:text nd) :line (:line nd) :col (:text-col nd)})]
                         (if (seq kids)
                           (let [r (build-kids kids {:tag :quote})
                                 g (update g :after into (:kids r))
                                 [out a] (close out g)]
                             (recur (next nodes) out nil :block (into given a)))
                           (recur (next nodes) out g :group given)))
                :item  (recur (next nodes) out (update g :items conj (item-block nd)) :group given)
                :row   (recur (next nodes) out (update g :rows conj (if (:sep nd) {:sep nd} {:rec nd})) :group given)))

            (let [[out a] (close out g)
                  given (into given a)]
              (if (and (= kind :heading) (= 1 (:level nd)))
                ;; `#` heads the document, wherever it stands (@parser/heading)
                (let [[lead after] (head-block nd)]
                  (recur (next nodes) (-> out (into lead) (into after) (into (:kids (build-kids (:kids nd) {:tag :doc}))))
                         nil :doc given))
                (recur (next nodes) (into out (block-of nd)) nil :block given)))))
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
  "Compile `src` to {:tree doc :diagnostics [{:line :col :severity :kind :data} …]
  :unclosed [{:line :col :delimiter} …]}: the @block/document, the
  @parser/diagnostic|pl, and the opening delimiters with no closing partner,
  each once, at the first character it is left with. The document's blocks
  carry where they were read from as metadata (`::range`, `::targets`);
  positions count from 0."
  [src]
  (binding [*diags*     (atom [])
            *unclosed*  (atom [])
            *src-lines* (vec (str/split-lines src))]
    (let [{:keys [kids given]} (parse-lines (str/split-lines src) :doc)
          ;; every line that is not blank writes the document or a block in it
          written (keep-indexed (fn [i l] (when-not (str/blank? l) i)) *src-lines*)]
      {:tree        (cond-> (into [:doc] (concat given kids))
                      (seq written)
                      (ranged [(first written) (second (indent-of (nth *src-lines* (first written))))]
                              [(last written) (count (nth *src-lines* (last written)))]))
       :diagnostics @*diags*
       :unclosed    (vec (distinct @*unclosed*))})))

(defn parse
  "Compile a medl string into its document."
  [src]
  (:tree (parse* src)))

(defn diagnostics
  "The diagnostics the parser reports for `src`."
  [src]
  (:diagnostics (parse* src)))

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
