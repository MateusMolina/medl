;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns site.highlight
  "A lexical highlighter for the website's code: medl text and EDN, split into
  [class text] runs whose classes are those of spec/highlight.medl (:marker,
  :heading, :strong, :emphasis, :code, :math, :comment, :reference, :id, :tag,
  :string, :data, :escape). It reads characters, not the parsed document, so
  it approximates the highlighters medl ships; it only colours the site. Used
  by the renderer (tools/site.clj) and the live editor (site.editor)."
  (:require [clojure.string :as str]))

(defn- at
  "The match of `re`, anchored with ^, at index `i` of `s`, as a string."
  [re s i]
  (let [m (re-find re (subs s i))]
    (if (vector? m) (first m) m)))

(defn- merge-runs [runs]
  (reduce (fn [acc [c t :as r]]
            (cond
              (= "" t) acc
              (and (seq acc) (= c (first (peek acc))))
              (conj (pop acc) [c (str (second (peek acc)) t)])
              :else (conj acc r)))
          [] runs))

;; ------------------------------------------------------------------ EDN

(def ^:private atom-chars "[^\\s\\[\\](){}\",;]")

(def ^:private id-re #"^::[A-Za-z0-9](?:[A-Za-z0-9.*+!\-_?$%&=<>:#]*[A-Za-z0-9+\-$%&=<>#])?")
(def ^:private kw-re #"^:[^\s\[\](){}\",;:](?:[^\s\[\](){}\",;:]|:(?!:[A-Za-z0-9]))*")

(defn- edn-token
  "The token at `j`: [kind text], kind one of :ws :id :open-prose :open :close
  :string :comment :reference :keyword :data :other."
  [s j medn?]
  (or (some-> (at #"^\s+" s j) (->> (vector :ws)))
      (when medn? (some-> (at id-re s j) (->> (vector :id))))
      (when medn? (when (str/starts-with? (subs s j) "{{") [:open-prose "{{"]))
      (some-> (at #"^(#\{|[\[({])" s j) (->> (vector :open)))
      (some-> (at #"^[\])}]" s j) (->> (vector :close)))
      (some-> (at #"^\"(?:[^\"\\]|\\[\s\S])*\"?" s j) (->> (vector :string)))
      (some-> (at #"^;[^\n]*" s j) (->> (vector :comment)))
      (when medn?
        (some-> (at (re-pattern (str "^@" atom-chars "+")) s j)
                (str/replace #"[.:!?_*]+$" "")
                (->> (vector :reference))))
      (some-> (at (if medn? kw-re (re-pattern (str "^:" atom-chars "*"))) s j) (->> (vector :keyword)))
      (some-> (at (re-pattern (str "^" atom-chars "+")) s j) (->> (vector :data)))
      [:other (subs s j (inc j))]))

(declare prose)

(defn- edn-form
  "Runs for the EDN from `i`: in medn (`medn?`), the one bracket that starts
  at `i`, up to its closing `]` or a blank line; otherwise all of `s`.
  Returns [runs end]."
  [s i medn?]
  (loop [j i depth 0 first? false runs []]
    (if (or (>= j (count s))
            (and medn? (pos? depth) (at #"^\n[ \t]*\n" s j)))
      [runs j]
      (let [[kind t] (edn-token s j medn?)
            j'       (+ j (count t))]
        (case kind
          :ws    (recur j' depth first? (conj runs [nil t]))
          :open  (recur j' (inc depth) true (conj runs [nil t]))
          :close (if (and medn? (= 1 depth))
                   [(conj runs [nil t]) j']
                   (recur j' (max 0 (dec depth)) false (conj runs [nil t])))
          :open-prose (let [[pruns k] (prose s j' nil :braces)
                            close (if (str/starts-with? (subs s k) "}}") "}}" "")]
                        (recur (+ k (count close)) depth false
                               (-> runs (conj [nil t]) (into pruns) (conj [nil close]))))
          :keyword (recur j' depth false (conj runs [(if first? :tag :data) t]))
          (if (and medn? (zero? depth))
            [(conj runs [({:id :id} kind) t]) j']
          (recur j' depth false
                 (conj runs [({:id :id :string :string :comment :comment
                               :reference :reference :data :data} kind) t]))))))))

(defn edn
  "The runs of EDN text `s`."
  [s]
  (merge-runs (first (edn-form s 0 false))))

;; ---------------------------------------------------------------- prose

(defn- word-char? [c] (boolean (and c (re-find #"[A-Za-z0-9]" c))))

(defn- prose
  "Runs for prose from `i`, plain text classed `base`, up to the end of the
  line (`stop` :line) or to a `}}` (`stop` :braces). Returns [runs end]."
  [s i base stop]
  (loop [j i runs []]
    (let [r    (subs s j)
          prev (when (pos? j) (subs s (dec j) j))]
      (cond
        (or (= "" r)
            (and (= stop :line) (str/starts-with? r "\n"))
            (and (= stop :braces) (str/starts-with? r "}}")))
        [runs j]

        (and (or (nil? prev) (re-find #"\s" prev)) (at #"^;;+(\s|$)" s j))
        (let [t (at #"^[^\n]*" s j)
              t (if (= stop :braces) (first (str/split t #"\}\}" 2)) t)]
          (recur (+ j (count t)) (conj runs [:comment t])))

        :else
        (let [[cls t]
              (or (some->> (at #"^\\[\s\S]" s j) (vector :escape))
                  (some->> (at #"^``[^\n]*?``" s j) (vector :code))
                  (some->> (at #"^`[^`\n]*`" s j) (vector :code))
                  (some->> (at #"^\$[^$\n]+\$" s j) (vector :math))
                  (some->> (at #"^\*\*[^\n]*?\*\*" s j) (vector :strong))
                  (some->> (at #"^~~[^\n]*?~~" s j) (vector :strikethrough))
                  (when-not (word-char? prev)
                    (some->> (at #"^_[^_\n]+_(?![A-Za-z0-9])" s j) (vector :emphasis)))
                  (some->> (at #"^@\[[^\]\n]*\]" s j)
                           (#(vector (if (re-find #"://|^@\[\s*mailto:" %) :link :reference) %)))
                  (some-> (at #"^@[A-Za-z0-9][^\s\[\](){}\",;]*" s j)
                          (str/replace #"[.:!?_*]+$" "")
                          (->> (vector :reference)))
                  (when-not (and prev (re-find #"[A-Za-z0-9/.\-:_]" prev))
                    (some->> (at id-re s j) (vector :id)))
                  (when (at #"^\[\s*[:\[@]" s j) [:bracket nil])
                  [base (subs s j (inc j))])]
          (if (= :bracket cls)
            (let [[bruns k] (edn-form s j true)] (recur k (into runs bruns)))
            (recur (+ j (count t)) (conj runs [cls t]))))))))

;; ----------------------------------------------------------------- lines

(defn medl
  "The runs of medl text `s`."
  [s]
  (loop [i 0 runs [] fence nil]
    (if (>= i (count s))
      (merge-runs runs)
      (let [line   (at #"^[^\n]*\n?" s i)
            indent (at #"^[ \t]*" s i)
            body   (subs line (count indent))
            j      (+ i (count indent))]
        (cond
          fence
          (recur (+ i (count line)) (conj runs [fence line])
                 (when-not (re-find #"^(```|\$\$)" body) fence))

          (re-find #"^(```|\$\$)" body)
          (recur (+ i (count line)) (conj runs [nil indent] [(if (str/starts-with? body "$$") :math :code) line])
                 (if (str/starts-with? body "$$") :math :code))

          :else
          (let [[mcls m] (or (some->> (at #"^#+(?=\s|$)" s j) (vector :marker))
                             (some->> (at #"^(-|\d+\.)(?=\s)" s j) (vector :marker))
                             [nil ""])
                base       (cond (and (= :marker mcls) (str/starts-with? m "#")) :heading
                                 (at #"^\[\s*[:\[@]" s j) :heading)
                [oruns k]  (if (and (nil? mcls) base)
                             (edn-form s j true)
                             [[] (+ j (count m))])
                [pruns e]  (prose s k base :line)
                nl         (if (str/starts-with? (subs s e) "\n") "\n" "")]
            (recur (+ e (count nl))
                   (-> runs (conj [nil indent] [mcls m]) (into oruns) (into pruns) (conj [nil nl]))
                   nil)))))))

(defn lines
  "Runs split into lines: for each line of the text, {:indent n :runs […]},
  `n` the columns of whitespace it starts with. A text that ends with a line
  break has no empty line after it."
  [runs]
  (let [ls (reduce (fn [acc [c t]]
                     (reduce (fn [acc [i part]]
                               (let [acc (if (pos? i) (conj acc []) acc)]
                                 (if (= "" part) acc (update acc (dec (count acc)) conj [c part]))))
                             acc
                             (map-indexed vector (str/split t #"\n" -1))))
                   [[]] runs)
        ls (if (and (> (count ls) 1) (empty? (peek ls))) (pop ls) ls)]
    (mapv (fn [l] {:indent (count (re-find #"^[ \t]*" (apply str (map second l)))) :runs l}) ls)))
