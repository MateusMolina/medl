;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.parser
  "Compile a medl markdown document into its EDN tree.

  The input is markdown-with-EDN (see spec/proposal.md); the output is the
  pure-EDN block tree (see spec/proposal.clj). Every block has the shape
  [tag attrs? & children]."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.walk :as walk]))

;; ---------------------------------------------------------------------------
;; inline parsing
;; ---------------------------------------------------------------------------

(declare inline-parse)

(defn- balanced-paren-end
  "Index of the `)` that closes the `(` at `start` in `s`, honouring strings."
  [s start]
  (loop [i start, depth 0, in-str false]
    (let [c (.charAt s i)]
      (cond
        in-str (cond
                 (= c \\) (recur (+ i 2) depth true)
                 (= c \") (recur (inc i) depth false)
                 :else    (recur (inc i) depth true))
        (= c \") (recur (inc i) depth true)
        (= c \() (recur (inc i) (inc depth) false)
        (= c \)) (if (= depth 1) i (recur (inc i) (dec depth) false))
        :else    (recur (inc i) depth false)))))

;; The name of a reference target after `@`: a keyword name, `/`-namespaced for
;; cross-document refs, `.`-segmented for a dotted qualifier. No leading `:` —
;; the `@` replaces it. A trailing `.` is prose (a sentence period), so a dot is
;; only part of the name when followed by more name chars.
(def ^:private ref-name-rx "[A-Za-z][A-Za-z0-9/_-]*(?:\\.[A-Za-z0-9/_-]+)*")

(defn- name->kw
  "A bare reference name (no leading `:`) → its keyword. Only the basename of a
  `path/to/file/id` shorthand is significant, so `path/to/file/id` → `:file/id`."
  [s]
  (if (str/includes? s "/")
    (let [segs (str/split s #"/")]
      (keyword (last (butlast segs)) (last segs)))
    (keyword s)))

(defn- ref-node
  "Assemble a [:ref …] node from parsed targets + an optional display."
  [targets display]
  (let [target (if (= 1 (count targets)) (first targets) (vec targets))]
    (if display [:ref {:display display} target] [:ref target])))

(def ^:private ref-name-only (re-pattern (str "^@(" ref-name-rx ")")))

;; An attribute selector name after `@id:` — a simple keyword name.
(def ^:private attr-name-rx "[A-Za-z][A-Za-z0-9*+!?_-]*")
(def ^:private attr-sel-pat (re-pattern (str "^:(" attr-name-rx ")")))

;; Sentence/clause punctuation that trails a bare `@id|cmd` in prose must stay in
;; the prose, never be swallowed into the display — so "(see @x|pl)." keeps the
;; `).` outside the reference. A quoted alias that really ends in punctuation is
;; delimited by its closing quote; a spaced alias uses the bracket form `[@x|…]`.
(def ^:private ref-display-trailing #"[.,;:!?)\]}\"']+$")

(defn- bare-display
  "The `:display` value of a bare ref, read from the text `after` the `@name`
  (@disc009/iss-refdisplay). Three selectors: `:attr` → an attribute keyword;
  `|\"quoted\"` → a literal string alias (no spaces bare — use brackets for
  those); `|word` → a renderer command `:command/word`. Returns
  [display extra-chars-consumed]; [nil 0] when no selector is present."
  [after]
  (cond
    ;; `:attr` — attribute selector
    (re-find attr-sel-pat after)
    (let [[m a] (re-find attr-sel-pat after)] [(keyword a) (count m)])

    ;; `|"quoted alias"` — literal string (bare form: no spaces/quotes inside)
    (str/starts-with? after "|\"")
    (if-let [close (str/index-of after "\"" 2)]
      [(subs after 2 close) (inc close)]
      [nil 0])

    ;; `|word` — a renderer command in the implicit `command` namespace
    (str/starts-with? after "|")
    (let [[_ w] (re-find #"^\|([^\s\]}]+)" after)
          w'    (some-> w (str/replace ref-display-trailing ""))]
      (if (not-empty w')
        [(keyword "command" w') (inc (count w'))]     ; `|` + kept word; trailing punct stays in prose
        [nil 0]))

    :else [nil 0]))

(defn- read-bare-ref
  "Parse a bare `@name` with an optional display selector at index `i`
  (s[i] = \\@). Returns [node end-index], or nil when no name follows the `@`."
  [s i]
  (when-let [[whole nm] (re-find ref-name-only (subs s i))]
    (let [after           (subs s (+ i (count whole)))
          [display extra] (bare-display after)]
      [(ref-node [(name->kw nm)] display) (+ i (count whole) extra)])))

(defn- read-ref-group
  "Parse a bracketed reference group `[@a @b …]` / `[@id|spaced alias]` at index
  `i` (s[i] = \\[). Returns [node end-index], or nil when the brackets are not a
  ref group (first non-space inside is not `@`, or no closing `]`). Several
  `@`-targets become one multi-target ref; a `|display` is honoured only on a
  single target and is always a literal string alias (spaced aliases are why
  brackets exist — @disc009/iss-refdisplay)."
  [s i]
  (let [close (.indexOf s "]" i)]
    (when (pos? close)
      (let [inner (str/trim (subs s (inc i) close))]
        (when (str/starts-with? inner "@")
          (let [toks    (->> (str/split inner #"(?=@)") (remove str/blank?) (map str/trim))
                parsed  (map (fn [t]
                               (let [[nm dp] (str/split (subs t 1) #"\|" 2)]
                                 [(name->kw (str/trim nm)) (when dp (str/trim dp))]))
                             toks)
                targets (mapv first parsed)
                display (some second parsed)]
            [(ref-node targets (when (= 1 (count targets)) display)) (inc close)]))))))

(defn- ref-start?
  "Is the `@` at index `i` a reference start (not mid-word, e.g. an email)?"
  [s i]
  (or (zero? i)
      (let [p (.charAt s (dec i))]
        (not (or (Character/isLetterOrDigit p) (#{\/ \. \_ \-} p))))))

(defn- sugar-refs
  "Rewrite the reference sigils — bare `@name` and bracketed `[@a @b …]` — to
  their `[:ref …]` EDN forms in `s`, so refs work inside EDN islands and
  attribute maps too, not only prose. String literals are skipped, so an `@…`
  written inside a code or EDN string body stays literal text."
  [s]
  (let [n (count s), sb (StringBuilder.)]
    (loop [i 0, in-str false]
      (if (>= i n)
        (.toString sb)
        (let [c (.charAt s i)]
          (cond
            in-str
            (cond
              (= c \\) (do (.append sb c)
                           (when (< (inc i) n) (.append sb (.charAt s (inc i))))
                           (recur (+ i 2) true))
              (= c \") (do (.append sb c) (recur (inc i) false))
              :else    (do (.append sb c) (recur (inc i) true)))

            (= c \") (do (.append sb c) (recur (inc i) true))

            (= c \[)
            (if-let [[node end] (read-ref-group s i)]
              (do (.append sb (pr-str node)) (recur end false))
              (do (.append sb c) (recur (inc i) false)))

            (and (= c \@) (ref-start? s i))
            (if-let [[node end] (read-bare-ref s i)]
              (do (.append sb (pr-str node)) (recur end false))
              (do (.append sb c) (recur (inc i) false)))

            :else (do (.append sb c) (recur (inc i) false))))))))

;; An id name inside the `{#id}` shorthand — a keyword name (no `/` namespace).
(def ^:private id-name-rx "[A-Za-z][A-Za-z0-9._*+!?-]*")
(def ^:private sugar-id-pat (re-pattern (str "^\\{#(" id-name-rx ")")))

(defn- sugar-ids
  "Rewrite the `{#id …}` attribute shorthand to `{:id :id …}`. Fires only on a
  `{` immediately followed by `#` and a letter, so the set `#{…}` and the reader
  discard `#_` are left untouched. String literals are skipped."
  [s]
  (let [n (count s), sb (StringBuilder.)]
    (loop [i 0, in-str false]
      (if (>= i n)
        (.toString sb)
        (let [c (.charAt s i)]
          (cond
            in-str
            (cond
              (= c \\) (do (.append sb c)
                           (when (< (inc i) n) (.append sb (.charAt s (inc i))))
                           (recur (+ i 2) true))
              (= c \") (do (.append sb c) (recur (inc i) false))
              :else    (do (.append sb c) (recur (inc i) true)))

            (= c \") (do (.append sb c) (recur (inc i) true))

            (and (= c \{) (< (+ i 2) n) (= (.charAt s (inc i)) \#)
                 (Character/isLetter (.charAt s (+ i 2))))
            (let [nm (second (re-find sugar-id-pat (subs s i)))]
              (.append sb "{:id :") (.append sb nm)
              (recur (+ i 2 (count nm)) false))

            :else (do (.append sb c) (recur (inc i) false))))))))

;; A class name inside the `.name` shorthand — a simple, CSS-like keyword name.
(def ^:private class-name-rx "[A-Za-z][A-Za-z0-9_-]*")
(def ^:private class-tok-pat (re-pattern (str "^\\.(" class-name-rx ")")))

(defn- sugar-classes
  "Inside an attribute map `{…}`, a run of `.name` tokens is the class shorthand:
  `{#a .x .y}` → `{:id :a :class [:x :y]}`, preserving source order. Fires only
  when the innermost open delimiter is `{` — so `(.method …)` interop in `:eval`
  lists and `[…]` vectors are left untouched — and on `.`+letter at a token
  boundary. String literals are skipped."
  [s]
  (let [n (count s), sb (StringBuilder.)
        ws? (fn [c] (Character/isWhitespace ^char c))]
    (loop [i 0, in-str false, stack [], run false, prev \space]
      (if (>= i n)
        (do (when run (.append sb \])) (.toString sb))
        (let [c (.charAt s i)]
          (cond
            in-str
            (cond
              (= c \\) (do (.append sb c)
                           (when (< (inc i) n) (.append sb (.charAt s (inc i))))
                           (recur (+ i 2) true stack run c))
              (= c \") (do (.append sb c) (recur (inc i) false stack run c))
              :else    (do (.append sb c) (recur (inc i) true stack run c)))

            ;; a string literal ends any open class run
            (= c \")
            (do (when run (.append sb \]))
                (.append sb c) (recur (inc i) true stack false c))

            ;; a `.name` class token, only directly inside a `{ … }` map
            (and (= c \.) (= (peek stack) \{)
                 (or run (= prev \{) (ws? prev))
                 (< (inc i) n) (Character/isLetter (.charAt s (inc i))))
            (let [nm (second (re-find class-tok-pat (subs s i)))]
              (.append sb (if run (str " :" nm) (str ":class [:" nm)))
              (recur (+ i 1 (count nm)) false stack true \x))

            ;; whitespace inside a run: stay open only if another `.name` follows
            (and run (ws? c))
            (let [j (loop [k i] (if (and (< k n) (ws? (.charAt s k))) (recur (inc k)) k))]
              (if (and (< (inc j) n) (= (.charAt s j) \.)
                       (Character/isLetter (.charAt s (inc j))))
                (recur j in-str stack true \space)
                (do (.append sb \]) (.append sb (subs s i j))
                    (recur j false stack false \space))))

            :else
            (let [_      (when run (.append sb \]))
                  stack' (cond (#{\{ \[ \(} c) (conj stack c)
                               (#{\} \] \)} c) (if (seq stack) (pop stack) stack)
                               :else stack)]
              (.append sb c)
              (recur (inc i) false stack' false c))))))))

(defn- math-boundary? [c]
  (or (Character/isWhitespace ^char c) (#{\{ \} \[ \] \( \) \,} c)))

(defn- sugar-math
  "Rewrite a bare `$…$` span in medn to `[:code {:lang :math} \"…\"]`, the same
  node it parses to in prose (@disc010/iss-attr-inline). It is the only prose
  sugar read in medn. It opens only at a token boundary and closes at a `$`
  followed by one, so a symbol like `a$b` is untouched; `$$` and string literals
  are left alone."
  [s]
  (let [n (count s), sb (StringBuilder.)]
    (loop [i 0, in-str false]
      (if (>= i n)
        (.toString sb)
        (let [c (.charAt s i)]
          (cond
            in-str
            (cond
              (= c \\) (do (.append sb c)
                           (when (< (inc i) n) (.append sb (.charAt s (inc i))))
                           (recur (+ i 2) true))
              (= c \") (do (.append sb c) (recur (inc i) false))
              :else    (do (.append sb c) (recur (inc i) true)))

            (= c \") (do (.append sb c) (recur (inc i) true))

            (and (= c \$) (or (zero? i) (math-boundary? (.charAt s (dec i))))
                 (< (inc i) n) (not= \$ (.charAt s (inc i))))
            (let [close (loop [k (inc i)]
                          (let [k (.indexOf s "$" (int k))]
                            (cond (neg? k) nil
                                  (or (= (inc k) n) (math-boundary? (.charAt s (inc k)))) k
                                  :else (recur (inc k)))))
                  body  (when close (subs s (inc i) close))]
              (if (and body (not (str/includes? body "\n")))
                (do (.append sb (pr-str [:code {:lang :math} body])) (recur (inc close) false))
                (do (.append sb c) (recur (inc i) false))))

            :else (do (.append sb c) (recur (inc i) false))))))))

(defn desugar
  "Expand medl source sugar — `$…$` math, the reference sigils, the `{#id}` id
  shorthand, and the `.class` shorthand — into plain EDN before reading. Public
  so the analyzer can validate an attribute map the same way the reader does."
  [s]
  (-> s sugar-math sugar-refs sugar-ids sugar-classes))

(defn- balanced-brace-end
  "Index of the `}` closing the `{` at `start` in `s`, honouring strings; nil if
  unbalanced."
  [s start]
  (let [n (count s)]
    (loop [i start, depth 0, in-str false]
      (when (< i n)
        (let [c (.charAt s i)]
          (cond
            in-str   (cond (= c \\) (recur (+ i 2) depth true)
                           (= c \") (recur (inc i) depth false)
                           :else    (recur (inc i) depth true))
            (= c \") (recur (inc i) depth true)
            (= c \{) (recur (inc i) (inc depth) false)
            (= c \}) (if (= depth 1) i (recur (inc i) (dec depth) false))
            :else    (recur (inc i) depth false)))))))

(defn- with-attrs
  "Attach (merge) `attrs` as `node`'s attribute map."
  [node attrs]
  (if (map? (second node))
    (into [(first node) (merge (second node) attrs)] (drop 2 node))
    (into [(first node) attrs] (rest node))))

(defn- read-attrs-at
  "If `s` from index `i` is optional spaces/tabs then a balanced `{...}` that
  reads as an EDN map, return [attrs end-index]; else nil. This is rule 2 of
  @edn-in-prose — an attribute map adjacent to a block — applied inline."
  [s i]
  (let [n (count s)
        j (loop [k i] (if (and (< k n) (#{\space \tab} (.charAt s k))) (recur (inc k)) k))]
    (when (and (< j n) (= \{ (.charAt s j)))
      (when-let [end (balanced-brace-end s j)]
        (let [m (try (edn/read-string (desugar (subs s j (inc end)))) (catch Exception _ nil))]
          (when (map? m) [m (inc end)]))))))

(defn- word-char? [c] (or (Character/isLetterOrDigit ^char c) (= c \_)))

(defn- underscore-open?
  "May an underscore run of `len` chars at index `i` open emphasis? CommonMark's
  intraword rule: not preceded by a word char, and followed by a non-space — so
  the underscores in `snake_case` / `some_var` never open emphasis."
  [s i len]
  (let [n (count s)]
    (and (or (zero? i) (not (word-char? (.charAt s (dec i)))))
         (< (+ i len) n)
         (not (Character/isWhitespace (.charAt s (+ i len)))))))

(defn- underscore-close
  "Index of the closing `marker` run at/after `from` whose following char is not
  a word char (so an intraword underscore never closes emphasis); nil if none."
  [s from marker]
  (let [n (count s), len (count marker)]
    (loop [k from]
      (let [idx (.indexOf s marker k)]
        (cond
          (neg? idx) nil
          (let [a (+ idx len)] (or (>= a n) (not (word-char? (.charAt s a))))) idx
          :else (recur (inc idx)))))))

(defn inline-parse
  "Parse a run of prose into a vector of inline children (strings + blocks).
  A balanced `{...}` adjacent to an inline block is read as its attribute map."
  [s]
  (let [n (count s)]
    (loop [i 0, run (StringBuilder.), out []]
      (let [flush (fn [] (if (pos? (.length run)) (conj out (.toString run)) out))
            ;; emit a block parsed from [_, raw-end); attach an adjacent {...}
            ;; attribute map if present, then continue. Returns [after out'].
            emit  (fn [node raw-end]
                    (let [[node after] (if-let [[m e] (read-attrs-at s raw-end)]
                                         [(with-attrs node m) e]
                                         [node raw-end])]
                      [after (conj (flush) node)]))]
        (if (>= i n)
          (vec (flush))
          (let [c (.charAt s i)
                nxt (when (< (inc i) n) (.charAt s (inc i)))]
            (cond
              ;; inline code: a run of N backticks closes on the next run of N
              (= c \`)
              (let [m     (count (take-while #(= % \`) (subs s i)))
                    fence (apply str (repeat m \`))
                    end   (.indexOf s fence (+ i m))]
                (if (neg? end)
                  ;; unterminated run (e.g. a partial buffer): keep as text
                  (recur (+ i m) (doto run (.append fence)) out)
                  (let [raw  (subs s (+ i m) end)
                        body (if (and (> (count raw) 1)
                                      (str/starts-with? raw " ")
                                      (str/ends-with? raw " ")
                                      (not (str/blank? raw)))
                               (subs raw 1 (dec (count raw)))
                               raw)
                        [after out'] (emit [:code body] (+ end m))]
                    (recur after (StringBuilder.) out'))))

              ;; math $...$
              (= c \$)
              (let [end (.indexOf s "$" (inc i))
                    [after out'] (emit [:code {:lang :math} (subs s (inc i) end)] (inc end))]
                (recur after (StringBuilder.) out'))

              ;; bold **...**
              (and (= c \*) (= nxt \*))
              (let [end (.indexOf s "**" (+ i 2))
                    [after out'] (emit (into [:b] (inline-parse (subs s (+ i 2) end))) (+ end 2))]
                (recur after (StringBuilder.) out'))

              ;; italic *...*
              (= c \*)
              (let [end (.indexOf s "*" (inc i))
                    [after out'] (emit (into [:i] (inline-parse (subs s (inc i) end))) (inc end))]
                (recur after (StringBuilder.) out'))

              ;; bold __...__ (underscore; word-boundary rule, so identifiers
              ;; like snake_case are never mangled)
              (and (= c \_) (= nxt \_) (underscore-open? s i 2)
                   (underscore-close s (+ i 2) "__"))
              (let [end (underscore-close s (+ i 2) "__")
                    [after out'] (emit (into [:b] (inline-parse (subs s (+ i 2) end))) (+ end 2))]
                (recur after (StringBuilder.) out'))

              ;; italic _..._ (underscore)
              (and (= c \_) (not= nxt \_) (underscore-open? s i 1)
                   (underscore-close s (inc i) "_"))
              (let [end (underscore-close s (inc i) "_")
                    [after out'] (emit (into [:i] (inline-parse (subs s (inc i) end))) (inc end))]
                (recur after (StringBuilder.) out'))

              ;; strikethrough ~~...~~
              (and (= c \~) (= nxt \~))
              (let [end (.indexOf s "~~" (+ i 2))
                    [after out'] (emit (into [:s] (inline-parse (subs s (+ i 2) end))) (+ end 2))]
                (recur after (StringBuilder.) out'))

              ;; reference @name / @name|display
              (and (= c \@) (ref-start? s i) (read-bare-ref s i))
              (let [[node end] (read-bare-ref s i)
                    [after out'] (emit node end)]
                (recur after (StringBuilder.) out'))

              ;; bracketed reference group [@a @b] / [@id|spaced display]
              (and (= c \[) (read-ref-group s i))
              (let [[node end] (read-ref-group s i)
                    [after out'] (emit node end)]
                (recur after (StringBuilder.) out'))

              ;; link [text](url)
              (= c \[)
              (let [rb (.indexOf s "]" (inc i))
                    lp (when (and (pos? rb) (< (inc rb) n) (= (.charAt s (inc rb)) \()) (inc rb))
                    rp (when lp (.indexOf s ")" (inc lp)))]
                (if (and lp rp)
                  (let [[after out'] (emit (into [:link {:href (subs s (inc lp) rp)}]
                                                 (inline-parse (subs s (inc i) rb)))
                                           (inc rp))]
                    (recur after (StringBuilder.) out'))
                  (recur (inc i) (doto run (.append c)) out)))

              ;; eval !(...)
              (and (= c \!) (= nxt \())
              (let [close (balanced-paren-end s (inc i))
                    [after out'] (emit [:eval (edn/read-string (subs s (inc i) (inc close)))] (inc close))]
                (recur after (StringBuilder.) out'))

              :else
              (recur (inc i) (doto run (.append c)) out))))))))

;; ---------------------------------------------------------------------------
;; block helpers
;; ---------------------------------------------------------------------------

(declare leading-indent)

;; ---------------------------------------------------------------------------
;; comments (@disc010/iss-trailing-comment)
;; ---------------------------------------------------------------------------

(defn- comment-start
  "Index of the `;;` that opens a comment on line `s`, or nil. A comment opens at
  line start or after whitespace, never inside a code span, a `$…$` span, or a
  string inside a bracket/brace form — so `a;;b` in a URL stays text."
  [s]
  (let [n (count s)]
    (loop [i 0, code false, math false, str? false, depth 0]
      (when (< (inc i) n)
        (let [c (.charAt s i)]
          (cond
            str?  (cond (= c \\) (recur (+ i 2) code math true depth)
                        (= c \") (recur (inc i) code math false depth)
                        :else    (recur (inc i) code math true depth))
            code  (recur (inc i) (not= c \`) math false depth)
            (= c \`) (recur (inc i) true math false depth)
            math  (recur (inc i) false (not= c \$) false depth)
            (= c \$) (recur (inc i) false true false depth)
            (and (= c \") (pos? depth)) (recur (inc i) false false true depth)
            (#{\[ \{ \(} c) (recur (inc i) false false false (inc depth))
            (#{\] \} \)} c) (recur (inc i) false false false (max 0 (dec depth)))
            (and (= c \;) (= (.charAt s (inc i)) \;)
                 (or (zero? i) (Character/isWhitespace (.charAt s (dec i)))))
            i
            :else (recur (inc i) false false false depth)))))))

(defn- split-comment
  "[text comment] for line `s`: the text before a trailing `;;` (right-trimmed)
  and the comment's body, or [s nil] when the line has none."
  [s]
  (if-let [k (comment-start s)]
    [(str/trimr (subs s 0 k)) (str/trim (subs s (+ k 2)))]
    [s nil]))

(defn- comment-node [l] [:comment (str/trim (subs (str/triml l) 2))])

(defn- list-line
  "Describe a list-item line, or nil. A `[ ]`/`[x]` checkbox prefix marks the
  item as a task; the captured `:status` is `:open` or `:closed` (the `x` is
  case-insensitive)."
  [l]
  (when-let [[_ _ marker text] (re-matches #"(\s*)([-*]|\d+\.)\s+(.*)" l)]
    (let [[_ box body :as task] (re-matches #"\[([ xX])\]\s+(.*)" text)
          num (when-let [[_ d] (re-matches #"(\d+)\." marker)] (parse-long d))]
      (merge {:indent (leading-indent l)
              :type   (if num :ol :ul)
              :text   (if task body text)}
             (when num {:start num})
             (when task {:status (if (= box " ") :open :closed)})))))

(defn- read-list-item
  "One list item as its own block: `[:li …]` or `[:task {:status …} …]`, tagged
  (as metadata) with its list type and literal start number. Deeper lines become
  its children like any block's, and @nesting-rule merges adjacent sibling items
  into one `:ul`/`:ol` (@disc010/iss-list-break)."
  [li]
  (let [[text note] (split-comment (:text li))
        kids        (cond-> (vec (inline-parse text)) note (conj [:comment note]))]
    (with-meta (if-let [st (:status li)] (into [:task {:status st}] kids) (into [:li] kids))
               {:list-type (:type li) :start (:start li)})))

(declare matching-bracket)

(defn block-read-error
  "When the line `lt` opens a `[:…]` block that balances on the line but does not
  read as EDN (e.g. `{:symbol $\\pi$}`, where `\\p` is a bad character literal),
  return the reader's message; else nil. Lets one malformed block degrade to an
  `:error` node and a diagnostic instead of failing the whole document
  (@disc010/iss-attr-recovery)."
  [lt]
  (when-let [close (and (str/starts-with? lt "[:") (matching-bracket lt))]
    (try (edn/read-string (desugar (subs lt 0 (inc close)))) nil
         (catch Exception e (or (ex-message e) "malformed EDN")))))

(defn- error-node
  "A block that failed to read: its message and the source text, kept so a
  renderer can show it and the rest of the document still compiles."
  [message source]
  [:error {:message message} (str/trim source)])

(defn- read-edn-from
  "Read one EDN form beginning at line `i`; return [form next-i]."
  [lines i]
  (loop [acc "", j i]
    (when (>= j (count lines))
      (throw (ex-info "unbalanced EDN block" {:from i})))
    (let [acc' (str acc (nth lines j) "\n")
          ok   (try {:v (edn/read-string (desugar acc'))} (catch Exception _ nil))]
      (if ok [(:v ok) (inc j)] (recur acc' (inc j))))))

(defn block-error-at
  "When line `i` of `lines` opens a `[:…]` block that does not read — malformed
  on its line, or never balancing — return the message the parser puts in its
  `:error` node; else nil. The LSP's diagnostic for @disc010/iss-attr-recovery."
  [lines i]
  (let [lt (str/triml (nth lines i))]
    (when (str/starts-with? lt "[:")
      (if (matching-bracket lt)
        (block-read-error lt)
        (try (read-edn-from lines i) nil
             (catch Exception _ "unbalanced EDN block"))))))

(defn- split-row [l]
  (let [t (str/trim l)
        t (subs t 1 (dec (count t)))]
    (mapv str/trim (str/split t #"\|" -1))))

(defn- sep-row? [cells]
  (every? #(re-matches #":?-+:?" (str/trim %)) cells))

(defn- comment-line?
  "A medl line comment: `;;` at the start of the (trimmed) line. A single `;`
  in prose is literal text; inside EDN-literal islands normal EDN applies and
  the island reader handles `;`/`#_` itself."
  [l]
  (str/starts-with? (str/triml l) ";;"))

(defn- block-start? [l]
  (let [lt (str/triml l)]
    (or (re-matches #"#+\s+.*" l)
        (str/starts-with? lt "```")
        (str/starts-with? lt "$$")
        (str/starts-with? lt "|")
        (str/starts-with? lt ">")
        (str/starts-with? lt "[:")
        (comment-line? l)
        (some? (list-line l)))))

;; ---------------------------------------------------------------------------
;; block scanning
;; ---------------------------------------------------------------------------

(def ^:private tab-width 4)

(defn- leading-indent
  "Visual indentation column of `l`, expanding leading tabs to the next
  multiple of `tab-width` (tabs are allowed but normalized, never guessed at).
  nil for a blank line."
  [l]
  (when-not (str/blank? l)
    (let [n (count l)]
      (loop [i 0, col 0]
        (if (>= i n)
          col
          (case (.charAt l i)
            \space (recur (inc i) (inc col))
            \tab   (recur (inc i) (* tab-width (inc (quot col tab-width))))
            col))))))

;; ---------------------------------------------------------------------------
;; title-capture sugar (@disc009/iss-titlesugar)
;; ---------------------------------------------------------------------------

(defn- matching-bracket
  "Index of the `]` closing the `[` at index 0 of `s`, honouring strings, or nil
  when the form is not balanced within `s` (a multi-line EDN form)."
  [s]
  (let [n (count s)]
    (loop [i 0, depth 0, in-str false]
      (when (< i n)
        (let [c (.charAt s i)]
          (cond
            in-str    (cond (= c \\) (recur (+ i 2) depth true)
                            (= c \") (recur (inc i) depth false)
                            :else    (recur (inc i) depth true))
            (= c \")  (recur (inc i) depth true)
            (= c \[)  (recur (inc i) (inc depth) false)
            (= c \])  (if (= depth 1) i (recur (inc i) (dec depth) false))
            :else     (recur (inc i) depth false)))))))

(defn- opener?
  "A bracket **opener** — a block form of just a tag and an optional attribute
  map, with no content items. A content-complete form (`[:b \"x\"]`) is not an
  opener and is kept in place (@disc009/iss-titlesugar)."
  [form]
  (and (vector? form) (keyword? (first form))
       (empty? (if (map? (second form)) (drop 2 form) (rest form)))))

(defn- attach-title
  "Attach same-line trailing text after an opener as its `:title`, prose-parsed:
  a plain string stays a string, marked-up text becomes an inline vector."
  [form text]
  (let [tag   (first form)
        attrs (if (map? (second form)) (second form) {})
        inl   (vec (inline-parse text))
        title (if (and (= 1 (count inl)) (string? (first inl))) (first inl) inl)]
    [tag (assoc attrs :title title)]))

(defn- paragraph-text
  "Join a paragraph's lines into one prose string. Each `;;` note — a trailing
  one, or a whole `;;` line inside the run — is replaced by a sentinel holding its
  index, so it can come back as a `[:comment …]` exactly where it was written
  (D1) once the joined text is inline-parsed. Returns [text notes]."
  [ls]
  (loop [ls ls, sb (StringBuilder.), notes []]
    (if-let [l (first ls)]
      (let [mark (fn [note] (str "\u0001" (count notes) "\u0002"))]
        (if (comment-line? l)
          (let [note (second (comment-node l))]
            (.append sb (mark note))
            (recur (rest ls) sb (conj notes note)))
          (let [[text note] (split-comment (str/triml l))]
            (when (pos? (.length sb)) (.append sb " "))
            (.append sb text)
            (if note
              (do (.append sb (mark note)) (recur (rest ls) sb (conj notes note)))
              (recur (rest ls) sb notes)))))
      [(.toString sb) notes])))

(def ^:private sentinel-re #"\u0001(\d+)\u0002")

(defn- unsentinel
  "Expand the note sentinels left by `paragraph-text` in inline node `x` back
  into `[:comment …]` nodes. Returns a seq of nodes."
  [x notes]
  (cond
    (string? x)
    (let [m (re-matcher sentinel-re x)]
      (loop [from 0, out []]
        (if (.find m)
          (recur (.end m)
                 (cond-> out
                   (< from (.start m)) (conj (subs x from (.start m)))
                   true                (conj [:comment (nth notes (parse-long (.group m 1)))])))
          (cond-> out (< from (count x)) (conj (subs x from))))))

    (and (vector? x) (keyword? (first x)))
    [(into [(first x)] (mapcat #(unsentinel % notes) (rest x)))]

    :else [x]))

(defn- read-one-block
  "Read a single block beginning at content line `i` (assumed non-blank and not
  a comment). Returns [event next-i], where `event` is a heading map or a block
  node. Indentation/children handling is the caller's (@parse-region)."
  [lines i]
  (let [n  (count lines)
        l  (nth lines i)
        lt (str/triml l)]
    (cond
      (re-matches #"#+\s+.*" l)
      (let [[_ hashes title] (re-matches #"(#+)\s+(.*)" l)
            [title note]     (split-comment title)
            [attrs j] (if (and (< (inc i) n)
                               (str/starts-with? (str/triml (nth lines (inc i))) "{"))
                        (read-edn-from lines (inc i))
                        [nil (inc i)])]
        [{:heading (cond-> {:level (count hashes) :title (str/trim title) :attrs attrs}
                     note (assoc :note note))} j])

      (str/starts-with? lt "```")
      ;; the info line is `lang`, optionally followed by an attribute map:
      ;; ```lang {:id :x} / ```lang {#x} / ```{#x} / ```lang / ```
      (let [info  (str/trim (subs lt 3))
            brace (str/index-of info "{")
            lang  (str/trim (if brace (subs info 0 brace) info))
            attrs (when brace
                    (let [m (try (edn/read-string (desugar (subs info brace))) (catch Exception _ nil))]
                      (when (map? m) m)))
            end   (loop [k (inc i)]
                    (if (str/starts-with? (str/triml (nth lines k)) "```") k (recur (inc k))))
            body  (str/join "\n" (subvec lines (inc i) end))
            ;; an untagged fence has no language — omit :lang rather than emit the
            ;; empty keyword `:`, which is not readable EDN
            amap  (cond-> {}
                    (not (str/blank? lang)) (assoc :lang (keyword lang))
                    attrs                   (merge attrs))]
        [(if (empty? amap) [:code-block body] [:code-block amap body])
         (inc end)])

      (str/starts-with? lt "$$")
      (let [rest-of    (subs lt 2)
            inline-end (str/index-of rest-of "$$")]
        (if inline-end
          ;; single-line `$$ … $$`
          [[:code-block {:lang :math} (str/trim (subs rest-of 0 inline-end))] (inc i)]
          ;; multi-line display block: scan to the next line that is `$$`,
          ;; mirroring the fenced-code branch above
          (let [end  (loop [k (inc i)]
                       (cond
                         (>= k n) (throw (ex-info "unbalanced $$ block" {:from i}))
                         (str/starts-with? (str/triml (nth lines k)) "$$") k
                         :else    (recur (inc k))))
                body (->> (cond->> (subvec lines (inc i) end)
                            (not (str/blank? rest-of)) (into [rest-of]))
                          (str/join "\n")
                          str/trim)]
            [[:code-block {:lang :math} body] (inc end)])))

      (str/starts-with? lt "|")
      (let [end   (loop [k i]
                    (if (and (< k n) (str/starts-with? (str/triml (nth lines k)) "|"))
                      (recur (inc k)) k))
            rows  (mapv split-row (subvec lines i end))
            rows  (remove sep-row? rows)
            [attrs j] (if (and (< end n) (str/starts-with? (str/triml (nth lines end)) "{"))
                        (read-edn-from lines end)
                        [nil end])
            head  (into [:tr] (map #(into [:th] (inline-parse %)) (first rows)))
            body  (into [:tbody] (map (fn [r] (into [:tr] (map #(into [:td] (inline-parse %)) r)))
                                      (rest rows)))
            table (if attrs
                    [:table attrs [:thead head] body]
                    [:table [:thead head] body])]
        [table j])

      (str/starts-with? lt ">")
      (let [end   (loop [k i]
                    (if (and (< k n) (str/starts-with? (str/triml (nth lines k)) ">"))
                      (recur (inc k)) k))
            text  (->> (subvec lines i end)
                       (map #(str/replace-first (str/triml %) #">\s?" ""))
                       (str/join "\n"))
            [attrs j] (if (and (< end n) (str/starts-with? (str/triml (nth lines end)) "{"))
                        (read-edn-from lines end)
                        [nil end])]
        [(into (if attrs [:quote attrs] [:quote]) (inline-parse text)) j])

      (list-line l)
      [(read-list-item (list-line l)) (inc i)]

      (str/starts-with? lt "[:")
      (if-let [close (matching-bracket lt)]
        ;; the form is balanced on this one line: capture same-line trailing text
        ;; after an opener as its :title; a content-complete form keeps its shape.
        ;; A trailing `;;` comment becomes the block's first child.
        (if-let [err (block-read-error lt)]
          [(error-node err lt) (inc i)]
          (let [form       (edn/read-string (desugar (subs lt 0 (inc close))))
                [raw note] (split-comment (subs lt (inc close)))
                trailing   (str/trim raw)
                note       (when note [:comment note])]
            (cond
              (empty? trailing) [(cond-> form note (conj note)) (inc i)]
              ;; opener + trailing text → :title
              (opener? form)    [(cond-> (attach-title form trailing) note (conj note)) (inc i)]
              ;; content-complete form + prose → prose: a paragraph holding the form
              :else             [(with-meta (cond-> (into [:p form] (inline-parse raw)) note (conj note))
                                            {:prose true})
                                 (inc i)])))
        ;; a multi-line EDN form: read it as before (no trailing-title capture);
        ;; one that never balances degrades to an error node on its first line
        (try (read-edn-from lines i)
             (catch Exception _ [(error-node "unbalanced EDN block" lt) (inc i)])))

      :else
      (let [ci   (leading-indent l)
            end  (loop [k i]
                   (let [lk (when (< k n) (nth lines k))]
                     (cond
                       (or (nil? lk) (str/blank? lk)) k
                       ;; a `;;` line inside the run is a note, not a break (D11)
                       (and (> k i) (comment-line? lk)) (recur (inc k))
                       (and (> k i)
                            (or (block-start? lk)
                                (not= (leading-indent lk) ci)
                                ;; a {...} line after the paragraph is its attribute
                                ;; map (attached by parse-region), not prose
                                (str/starts-with? (str/triml lk) "{")))
                       k
                       :else (recur (inc k)))))
            [text notes] (paragraph-text (subvec lines i end))]
        [(with-meta (into [:p] (mapcat #(unsentinel % notes) (inline-parse text)))
                    {:prose true})
         end]))))

(defn- attach-block-attrs
  "Rule 2 of @edn-in-prose at block level: a balanced `{...}` on the line
  right after a block reads as its attribute map. Returns [node next-i]."
  [lines ev j]
  (if (and (vector? ev) (keyword? (first ev))
           (< j (count lines))
           (str/starts-with? (str/triml (nth lines j)) "{"))
    (let [[m j2] (try (read-edn-from lines j) (catch Exception _ [nil j]))]
      (if (map? m) [(with-attrs ev m) j2] [ev j]))
    [ev j]))

;; @nesting-rule (@disc010): (1) a line's parent is the nearest line above with
;; strictly less indentation — every block, prose included, takes the deeper
;; lines below it as children; (2) some sugars merge adjacent siblings of their
;; own kind — consecutive prose lines into one `:p` (joined with a space), list
;; items into one `:ul`/`:ol`. A blank line breaks adjacency, and so do a
;; paragraph's own children; `;;` lines never do.

(def ^:private leaf-tags
  "Blocks whose body is raw (code, a table, a quote) or already final: a `;;`
  note after one is its sibling, never its child."
  #{:code-block :table :quote :error :comment})

(defn- container? [ev]
  (and (vector? ev) (keyword? (first ev)) (not (leaf-tags (first ev)))))

(defn- prose? [ev] (and (vector? ev) (:prose (meta ev)) (not (map? (second ev)))))

(defn- open-prose?
  "Prose that the next prose line may continue: a paragraph with no child block —
  its own children close it (C3; the indented-outline case in @disc010)."
  [ev]
  (and (prose? ev) (not (:has-kids (meta ev)))))

(defn- list-node? [ev] (and (vector? ev) (:list (meta ev))))

(defn- add-sibling
  "Append block `ev` to the sibling events `evs`, applying the merge rule, one
  join per sugar (D10): prose continues the paragraph of the prose line directly
  above it (a child block in between closes that paragraph); a list item joins
  the open list of its type unless a blank line separates them, its predecessor's
  children notwithstanding; otherwise a list item opens a new list, numbered from
  its literal start (D9)."
  [evs ev gap?]
  (let [prev (peek evs)]
    (cond
      (and (not gap?) (open-prose? prev) (prose? ev))
      (let [[x & more] (rest ev)
            joined     (if (string? x) (cons (str " " x) more) (cons " " (rest ev)))]
        (conj (pop evs) (with-meta (into prev joined) (meta prev))))

      (:list-type (meta ev))
      (let [{:keys [list-type start]} (meta ev)]
        (if (and (not gap?) (list-node? prev) (= list-type (first prev)))
          (conj (pop evs) (with-meta (conj prev ev) (meta prev)))
          (conj evs (with-meta (cond-> [list-type]
                                 (and start (not= 1 start)) (conj {:start start})
                                 true (conj ev))
                               {:list true}))))

      :else (conj evs ev))))

(defn- append-notes
  "Attach `;;` notes to `ev` as its last children — into a list's last item."
  [ev notes]
  (if (list-node? ev)
    (with-meta (conj (pop ev) (into (peek ev) notes)) (meta ev))
    (with-meta (into ev notes) (meta ev))))

(defn- parse-region
  "Parse the blocks whose indentation exceeds `min-indent`, starting at line `i`,
  per @nesting-rule. Each block's deeper lines are parsed recursively as its
  children. A `;;` line attaches to the block of the line above it (D11) — inline
  inside a paragraph (read by `read-one-block`), the last child of an item or
  opener — and is a sibling after a blank line or a raw block. Returns
  [events next-i gap?], where `gap?` says a blank line came right before next-i,
  so the caller's adjacency sees blanks consumed inside a child region."
  [lines i min-indent]
  (let [n (count lines)]
    (loop [i i, evs [], gap? false]
      (if (>= i n)
        [evs i gap?]
        (let [l (nth lines i)]
          (cond
            (str/blank? l) (recur (inc i) evs true)

            (comment-line? l)
            (if (and gap? (<= (leading-indent l) min-indent))
              [evs i gap?]                  ; after a blank line, indentation decides
              (let [j     (loop [k i] (if (and (< k n) (comment-line? (nth lines k))) (recur (inc k)) k))
                    notes (mapv comment-node (subvec lines i j))
                    prev  (peek evs)]
                (recur j
                       (if (and (not gap?) (container? prev))
                         (conj (pop evs) (append-notes prev notes))
                         (into evs notes))
                       gap?)))

            :else
            (let [ci (leading-indent l)]
              (if (<= ci min-indent)
                [evs i gap?]
                (let [[ev j] (read-one-block lines i)]
                  (if (:heading ev)
                    (recur j (conj evs ev) false)
                    (let [[ev j]   (attach-block-attrs lines ev j)
                          [kids k kgap?] (parse-region lines j ci)
                          ;; a raw block keeps leading notes as siblings, not children
                          [hoist kids] (if (leaf-tags (first ev))
                                         (split-with #(and (vector? %) (= :comment (first %))) kids)
                                         [nil kids])
                          ev       (with-meta (into ev kids)
                                     (cond-> (meta ev)
                                       (some #(not (and (vector? %) (= :comment (first %)))) kids)
                                       (assoc :has-kids true)))]
                      (recur k (into (add-sibling evs ev gap?) hoist) kgap?))))))))))))

(defn- parse-blocks
  "Scan lines into a flat vector of events: heading maps and block nodes."
  [lines start]
  (first (parse-region lines start -1)))

;; ---------------------------------------------------------------------------
;; section nesting
;; ---------------------------------------------------------------------------

(defn- frame->node [{:keys [level attrs children]}]
  (into [(if (zero? level) :doc :sec) attrs] children))

(defn- pop-to [stack level]
  (loop [stack stack]
    (let [top (peek stack)]
      (if (and (> (count stack) 1) (>= (:level top) level))
        (let [node   (frame->node top)
              stack  (pop stack)
              parent (update (peek stack) :children conj node)]
          (recur (conj (pop stack) parent)))
        stack))))

(defn- build-tree [doc-attrs events]
  (loop [stack [{:level 0 :attrs doc-attrs :children []}], evs events]
    (if (empty? evs)
      (frame->node (peek (pop-to stack 1)))
      (let [e (first evs)]
        (if-let [{:keys [level title attrs]} (:heading e)]
          (recur (conj (pop-to stack level)
                       {:level level :attrs (merge {:title title} attrs)
                        :children (if-let [note (:note (:heading e))] [[:comment note]] [])})
                 (rest evs))
          (recur (conj (pop stack) (update (peek stack) :children conj e))
                 (rest evs)))))))

;; ---------------------------------------------------------------------------
;; hidden postfix sugar (@disc009/iss-hidden)
;; ---------------------------------------------------------------------------

(defn- normalize-classes
  "`:class` is a vector of keywords (@disc010/iss-classes, D5): a lone keyword or
  a set normalizes to one (a set, having no order, is sorted). The block tag is
  not written in — `medl.query/has-class` counts it."
  [tree]
  (walk/postwalk
    (fn [x]
      (if (and (vector? x) (keyword? (first x)) (map? (second x)))
        (let [c (:class (second x))]
          (cond
            (keyword? c) (assoc x 1 (assoc (second x) :class [c]))
            (set? c)     (assoc x 1 (assoc (second x) :class (vec (sort c))))
            (seq? c)     (assoc x 1 (assoc (second x) :class (vec c)))
            :else        x))
        x))
    tree))

(defn- desugar-hidden
  "A trailing `-` on a block's *tag* keyword desugars to `{:hidden true}`, so
  `[:def-]` reads as `[:def {:hidden true}]`. The `-` must be the last char of
  the tag name (leaving a non-empty name), so interior hyphens are untouched —
  `:code-block` is safe, `:code-block-` is a hidden code-block. Composes with the
  id/title sugars, which live on the attribute map this pass merges into."
  [tree]
  (walk/postwalk
    (fn [x]
      (if (and (vector? x) (keyword? (first x)))
        (let [t (first x), nm (name (first x))]
          (if (and (str/ends-with? nm "-") (> (count nm) 1) (nil? (namespace t)))
            (let [tag'  (keyword (subs nm 0 (dec (count nm))))
                  attrs (assoc (if (map? (second x)) (second x) {}) :hidden true)
                  kids  (if (map? (second x)) (drop 2 x) (rest x))]
              (into [tag' attrs] kids))
            x))
        x))
    tree))

;; ---------------------------------------------------------------------------
;; entry points
;; ---------------------------------------------------------------------------

(defn frontmatter
  "The document's leading frontmatter attribute map (the `{…}` at the very top),
  or {} when the file opens with content. This is the map *before* the
  @disc009/iss-firstheader title-promotion sugar, so a caller can tell a
  frontmatter `:title` apart from one promoted out of a leading `#`."
  [src]
  (let [lines (vec (str/split-lines src))
        i0    (or (first (keep-indexed
                           (fn [i l] (when-not (or (str/blank? l) (comment-line? l)) i))
                           lines))
                  0)]
    (if (str/starts-with? (str/triml (nth lines i0 "")) "{")
      (try (first (read-edn-from lines i0)) (catch Exception _ {}))
      {})))

(defn- promote-first-header
  "@disc009/iss-firstheader: a leading level-1 `#` heading is sugar for the
  document title when the frontmatter sets no `:title`. Promote it — its heading
  text becomes `:title`, its other attributes merge into `:doc` (except `:id`, so
  the doc keeps its basename identity, @proposal/refs rule 3) — and it stops being
  a section. Returns [doc-attrs events]."
  [doc-attrs events]
  (let [h (:heading (first events))]
    (if (and (nil? (:title doc-attrs)) h (= 1 (:level h)))
      [(merge (dissoc (:attrs h) :id) doc-attrs {:title (:title h)})
       (cond->> (rest events) (:note h) (cons [:comment (:note h)]))]
      [doc-attrs events])))

(defn parse
  "Compile a medl markdown string into its EDN block tree."
  [src]
  (let [lines (vec (str/split-lines src))
        i0    (or (first (keep-indexed
                           (fn [i l] (when-not (or (str/blank? l) (comment-line? l)) i))
                           lines))
                  0)
        [doc-attrs start] (if (str/starts-with? (str/triml (nth lines i0 "")) "{")
                            (read-edn-from lines i0)
                            [{} i0])
        [doc-attrs events] (promote-first-header doc-attrs (parse-blocks lines start))]
    (-> (build-tree doc-attrs events) desugar-hidden normalize-classes)))

(defn normalize
  "Merge adjacent string children throughout the tree, for content comparison."
  [x]
  (if (and (vector? x) (keyword? (first x)))
    (let [parts (map normalize (rest x))
          merged (reduce (fn [acc p]
                           (if (and (string? p) (string? (peek acc)))
                             (conj (pop acc) (str (peek acc) p))
                             (conj acc p)))
                         [] parts)]
      (into [(first x)] merged))
    x))

(defn -main [& [in]]
  (println (pr-str (parse (slurp (or in "spec/proposal.md"))))))