;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.parser
  "Compile a medl markdown document into its EDN tree.

  The input is markdown-with-EDN (see spec/proposal.md); the output is the
  pure-EDN block tree (see spec/proposal.clj). Every block has the shape
  [tag attrs? & children]."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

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

(defn- display->val
  "A `|display` value: a leading `:` makes it a keyword hint, else a string."
  [s]
  (let [t (str/trim s)]
    (if (str/starts-with? t ":") (keyword (subs t 1)) t)))

(defn- ref-node
  "Assemble a [:ref …] node from parsed targets + an optional display."
  [targets display]
  (let [target (if (= 1 (count targets)) (first targets) (vec targets))]
    (if display [:ref {:display display} target] [:ref target])))

(def ^:private bare-ref-pat
  (re-pattern (str "^@(" ref-name-rx ")(?:\\|([^\\s\\]}]+))?")))

;; Sentence/clause punctuation that trails a bare `@id|display` in prose must
;; stay in the prose, never be swallowed into the display — so "(see @x|:short)."
;; keeps the `).` outside the reference. An alias that really ends in punctuation
;; uses the bracket form `[@x|…]`, whose display is delimited by `]`.
(def ^:private ref-display-trailing #"[.,;:!?)\]}\"']+$")

(defn- read-bare-ref
  "Parse a bare `@name` / `@name|display` at index `i` (s[i] = \\@). Trailing
  punctuation is left in the prose, never captured into the display.
  Returns [node end-index], or nil when no name follows the `@`."
  [s i]
  (when-let [[whole nm disp] (re-find bare-ref-pat (subs s i))]
    (let [kept     (not-empty (some-> disp (str/replace ref-display-trailing "")))
          consumed (cond
                     (nil? disp) (count whole)                             ; no `|display`
                     kept        (- (count whole) (- (count disp) (count kept)))
                     :else       (inc (count nm)))]                        ; display all punct → drop `|…`
      [(ref-node [(name->kw nm)] (when kept (display->val kept))) (+ i consumed)])))

(defn- read-ref-group
  "Parse a bracketed reference group `[@a @b …]` / `[@id|spaced display]` at
  index `i` (s[i] = \\[). Returns [node end-index], or nil when the brackets are
  not a ref group (first non-space inside is not `@`, or no closing `]`).
  Several `@`-targets become one multi-target ref; a `|display` is honoured only
  on a single target (spaced displays are why brackets exist)."
  [s i]
  (let [close (.indexOf s "]" i)]
    (when (pos? close)
      (let [inner (str/trim (subs s (inc i) close))]
        (when (str/starts-with? inner "@")
          (let [toks    (->> (str/split inner #"(?=@)") (remove str/blank?) (map str/trim))
                parsed  (map (fn [t]
                               (let [[nm dp] (str/split (subs t 1) #"\|" 2)]
                                 [(name->kw (str/trim nm)) (when dp (display->val dp))]))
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

(defn desugar
  "Expand medl source sugar — the reference sigils, the `{#id}` id shorthand, and
  the `.class` shorthand — into plain EDN before reading. Public so the analyzer
  can validate an attribute map the same way the reader does."
  [s]
  (-> s sugar-refs sugar-ids sugar-classes))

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

(defn- list-line
  "Describe a list-item line, or nil. A `[ ]`/`[x]` checkbox prefix marks the
  item as a task; the captured `:status` is `:open` or `:closed` (the `x` is
  case-insensitive)."
  [l]
  (when-let [[_ sp marker text] (re-matches #"(\s*)([-*]|\d+\.)\s+(.*)" l)]
    (let [[_ box body :as task] (re-matches #"\[([ xX])\]\s+(.*)" text)]
      (merge {:indent (count sp)
              :type   (if (re-matches #"\d+\." marker) :ol :ul)
              :text   (if task body text)}
             (when task {:status (if (= box " ") :open :closed)})))))

(defn- parse-list
  "Parse a (possibly nested) list starting at line `i`; return [node next-i]."
  [lines i]
  (let [base (:indent (list-line (nth lines i)))
        ltype (:type (list-line (nth lines i)))]
    (loop [i i, items []]
      (let [l  (when (< i (count lines)) (nth lines i))
            li (and l (list-line l))]
        (cond
          (nil? li)               [(into [ltype] items) i]
          (< (:indent li) base)   [(into [ltype] items) i]
          (> (:indent li) base)   (let [[sub j] (parse-list lines i)]
                                     (recur j (conj (pop items) (conj (peek items) sub))))
          (not= (:type li) ltype) [(into [ltype] items) i]
          :else                   (recur (inc i)
                                         (conj items
                                               (if-let [st (:status li)]
                                                 (into [:task {:status st}] (inline-parse (:text li)))
                                                 (into [:li] (inline-parse (:text li)))))))))))

(defn- read-edn-from
  "Read one EDN form beginning at line `i`; return [form next-i]."
  [lines i]
  (loop [acc "", j i]
    (when (>= j (count lines))
      (throw (ex-info "unbalanced EDN block" {:from i})))
    (let [acc' (str acc (nth lines j) "\n")
          ok   (try {:v (edn/read-string (desugar acc'))} (catch Exception _ nil))]
      (if ok [(:v ok) (inc j)] (recur acc' (inc j))))))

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
            [attrs j] (if (and (< (inc i) n)
                               (str/starts-with? (str/triml (nth lines (inc i))) "{"))
                        (read-edn-from lines (inc i))
                        [nil (inc i)])]
        [{:heading {:level (count hashes) :title (str/trim title) :attrs attrs}} j])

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
      (parse-list lines i)

      (str/starts-with? lt "[:")
      (read-edn-from lines i)

      :else
      (let [ci   (leading-indent l)
            end  (loop [k i]
                   (if (or (>= k n)
                           (str/blank? (nth lines k))
                           (block-start? (nth lines k))
                           (not= (leading-indent (nth lines k)) ci)
                           ;; a {...} line after the paragraph is its attribute
                           ;; map (attached by parse-region), not prose
                           (and (> k i) (str/starts-with? (str/triml (nth lines k)) "{")))
                     k (recur (inc k))))
            text (str/join " " (map str/triml (subvec lines i end)))]
        [(into [:p] (inline-parse text)) end]))))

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

(defn- parse-region
  "Parse blocks whose indentation exceeds `min-indent`, starting at line `i`.
  After a non-`#` block opener, following lines indented deeper than that
  opener's own column are parsed recursively and attached as its children;
  blank and comment lines never close a block. Returns [events next-i]."
  [lines i min-indent]
  (let [n (count lines)]
    (loop [i i, evs []]
      (if (>= i n)
        [evs i]
        (let [l (nth lines i)]
          (cond
            (str/blank? l)    (recur (inc i) evs)
            (comment-line? l) (recur (inc i) evs)
            :else
            (let [ci (leading-indent l)]
              (if (<= ci min-indent)
                [evs i]
                (let [[ev j] (read-one-block lines i)]
                  (if (:heading ev)
                    (recur j (conj evs ev))
                    (let [[ev j]   (attach-block-attrs lines ev j)
                          [kids k] (parse-region lines j ci)]
                      (recur k (conj evs (into ev kids))))))))))))))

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
                       {:level level :attrs (merge {:title title} attrs) :children []})
                 (rest evs))
          (recur (conj (pop stack) (update (peek stack) :children conj e))
                 (rest evs)))))))

;; ---------------------------------------------------------------------------
;; entry points
;; ---------------------------------------------------------------------------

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
                            [{} i0])]
    (build-tree doc-attrs (parse-blocks lines start))))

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