;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.cli
  "The `medl` command line (spec: @cli).

  Usage:
    medl parse <file>                print the file's document as EDN; diagnostics go to stderr
    medl analyze <root>              print the queried workspace of <root>, with each block's range
    medl query <root> <query>        print the result of one query block, written as EDN, over <root>
    medl rename <root> <f> <l> <c> <name>
                                     print the edits that rename the symbol at line l, character c of f
    medl remove <root> <f> <path>    print the edit that removes the block at <path> (EDN) of f
    medl lsp [--stdio]               run the language server on stdin and stdout

  Positions and ranges are [line character], from 0, characters counted in
  UTF-16 code units (@cli/written-range); a range ends right after its last
  character. A refused rename or removal is a usage error (@cli/usage).

  The specification workflow's tools (@workflow) are not part of it: they are
  bb tasks (`bb check-commit`, `bb open`, `bb trace`, `bb index`,
  `bb impl-test`) over medl.workflow.

  Under babashka this is `bb medl <subcommand> …`."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [medl.analyze :as a]
            [medl.lsp :as lsp]
            [medl.parser :as p]
            [medl.queries :as qs]
            [medl.query :as q])
  (:gen-class))

(def ^:private usage
  (str "usage: medl parse <file>\n"
       "       medl analyze <root>\n"
       "       medl query <root> <query>\n"
       "       medl rename <root> <file> <line> <character> <name>\n"
       "       medl remove <root> <file> <block-path>\n"
       "       medl lsp [--stdio]"))

(defn- fail
  "Write `msg` to stderr and give the usage-error status (@cli/usage)."
  [msg]
  (binding [*out* *err*] (println msg))
  2)

(defn- warn [& parts] (binding [*out* *err*] (println (apply str parts))))

(defn- block? [x] (and (vector? x) (keyword? (first x))))

;; --- parse -------------------------------------------------------------------

(defn parse-cmd
  "Print the document of the file at `in` as EDN to stdout (@cli/parse), and
  each diagnostic of severity `:warning` or `:error` the parser reports to
  stderr (@cli/diagnostics)."
  [in]
  (if-let [src (try (slurp in) (catch Exception _ nil))]
    (let [{:keys [tree diagnostics]} (p/parse* src)]
      (doseq [{:keys [line col severity kind data]} diagnostics
              :when (#{:error :warning} severity)]
        (warn in ":" (inc line) ":" (inc col) ": " (name severity) ": " (name kind) " " data))
      (prn tree)
      0)
    (fail (str "medl: cannot read " in))))

;; --- the workspace of a folder -------------------------------------------------

(defn- folder [r] (let [d (io/file r)] (when (.isDirectory d) d)))

(defn- parallel
  "`(mapv f xs)`, on as many threads as there are cores: documents parse
  independently."
  [f xs]
  (vec (pmap f xs)))

(defn- workspace
  "The @analysis/workspace of folder `dir`: for each medl file under it, sorted
  by path, {:path :src :diagnostics :doc}, `:doc` the parser's document with a
  first child `[:path p]`, `p` relative to `dir`, carrying the parser's ranges."
  [^java.io.File dir]
  (parallel
   (fn [[rel f]]
     (let [src (slurp f)
           {:keys [tree diagnostics]} (p/parse* src)]
       {:path rel :src src :diagnostics diagnostics
        :doc (with-meta (into [:doc [:path rel]] (rest tree)) (meta tree))}))
   (sort-by first (for [^java.io.File f (file-seq dir)
                        :when (and (.isFile f) (str/ends-with? (.getName f) ".medl"))]
                    [(-> (.relativize (.toPath dir) (.toPath f)) str (str/replace "\\" "/")) f]))))

(defn- ranges
  "{block-path range}: each of the blocks of `doc` written by a run of its own
  (@cli/analyze), its @cli/block-path to its @cli/written-range. Blocks analysis
  and the workspace add carry no range; an `[:id k]` written out gives its own
  run, not its keyword's."
  [doc]
  ;; one map, filled in a single walk: a block before the blocks in it
  (let [out (volatile! (transient {}))]
    (letfn [(walk [b ks]
              (let [m (meta b)]
                (when-let [r (or (::p/block-range m) (::p/range m))]
                  (vswap! out assoc! ks r)))
              (dotimes [i (count b)]
                (let [c (nth b i)]
                  (when (and (pos? i) (block? c)) (walk c (conj ks i))))))]
      (walk doc [])
      (persistent! @out))))

;; --- analyze ---------------------------------------------------------------------

(defn analyze-cmd
  "Print the queried workspace of folder `r`, {path {:document :ranges}}
  (@cli/analyze), and a message on stderr for each diagnostic the language server
  would give for one of its documents (@cli/analyze-diagnostics): no report a
  query result holds is one."
  [r]
  (if-let [dir (folder r)]
    (let [ws    (workspace dir)
          docs  (mapv :doc ws)
          res   (qs/queried-workspace (a/resolve-workspace docs))
          glued (a/glued-reports docs (into {} (for [{:keys [path diagnostics]} ws]
                                                 [path (filter #(= :glued (:kind %)) diagnostics)])))]
      (doseq [{:keys [path diagnostics]} ws
              {:keys [line col severity kind data]} diagnostics
              :when (#{:error :warning} severity)]
        (warn path ":" (inc line) ":" (inc col) ": " (name severity) ": " (name kind) " " data))
      (doseq [d res
              b (qs/outside-results d)
              :when (= :report (first b))
              :let [[_ s k & data] b]]
        (warn (second (second d)) ": " (name s) ": " (name k) (when (seq data) (str " " (pr-str (vec data))))))
      (doseq [{:keys [path data]} glued]
        (warn path ": warning: glued @" data))
      (prn (into (sorted-map) (parallel (fn [d] [(second (second d)) {:document d :ranges (ranges d)}]) res)))
      0)
    (fail (str "medl: cannot read the folder " r))))

;; --- positions in a text -----------------------------------------------------

(defn- offset
  "The index in `src` of the position `[line character]`."
  [^String src [l c]]
  (loop [i 0, l l]
    (if (zero? l)
      (+ i c)
      (let [nl (str/index-of src "\n" i)]
        (if nl (recur (inc nl) (dec l)) (+ (count src) c))))))

(defn- position
  "The position `[line character]` of index `i` in `src`."
  [^String src i]
  (let [pre (subs src 0 i)
        nl  (str/last-index-of pre "\n")]
    [(count (filter #{\newline} pre)) (if nl (- i (inc nl)) i)]))

(defn- edit-list
  "The @cli/edit-list of `edits`, ordered by path in @analysis/string-order,
  then by where each starts."
  [edits]
  (vec (sort (fn [x y]
               (let [c (q/string-compare (:path x) (:path y))]
                 (if (zero? c) (compare (first (:range x)) (first (:range y))) c)))
             edits)))

;; --- rename --------------------------------------------------------------------

(defn rename-cmd
  "Print the edits that renaming at line `l`, character `c` of `f` to `n` gives in
  the workspace of folder `r` (@cli/rename): one for each id and target the
  rename rewrites, over its range. A rename the language server refuses
  (@lsp/lsp-rename-refuse) is a usage error."
  [r f l c n]
  (let [dir (folder r)
        ws  (when dir (workspace dir))
        f   (str/replace f "\\" "/")
        l   (parse-long l)
        c   (parse-long c)
        src (into {} (map (juxt :path :src) ws))]
    (if-not (and dir l c (contains? src f))
      (fail usage)
      (let [entries (for [{:keys [path src]} ws] {:uri path :index (a/index path src)})
            lsp-ws  (group-by (comp :basename :index) entries)
            idx     (:index (first (filter #(= f (:uri %)) entries)))
            changes (a/rename idx lsp-ws {:line l :character c} n)]
        (if-not changes
          (fail (str "medl: cannot rename at " f " " l " " c " to " n))
          (do (prn (edit-list
                    (for [[uri es] changes
                          {{:keys [start end]} :range text :newText} es
                          :let [path (name uri)
                                s    (get src path)
                                rng  [[(:line start) (:character start)] [(:line end) (:character end)]]]
                          :when (not= text (subs s (offset s (first rng)) (offset s (second rng))))]
                      {:path path :range rng :text text})))
              0))))))

;; --- remove --------------------------------------------------------------------

(defn- without
  "`doc` with the block at block path `k` taken out, and the strings it leaves
  side by side joined into one (@cli/remove-check)."
  [doc k]
  (let [at  (vec (butlast k))
        i   (last k)
        cut (fn [v]
              (let [v (into (subvec v 0 i) (subvec v (inc i)))]
                (if (and (< 0 i (count v)) (string? (v (dec i))) (string? (v i)))
                  (into (conj (subvec v 0 (dec i)) (str (v (dec i)) (v i))) (subvec v (inc i)))
                  v)))]
    (if (empty? at) (cut doc) (update-in doc at cut))))

(defn- blank-run? [^String s] (every? #{\space \tab} s))

(defn- removal
  "[start end], the indices of `src` that removing the block at `k` of `doc`
  deletes: its own run (@cli/remove), widened to the attachment it alone fills
  with the whitespace @parser/attach-space drops before it (@cli/remove-attachment),
  and then to the lines it leaves blank (@cli/remove-line)."
  [src doc k [from to]]
  (let [s     (offset src from)
        e     (offset src to)
        n     (count src)
        line-start (fn [i] (if-let [nl (when (pos? i) (str/last-index-of src "\n" (dec i)))] (inc nl) 0))
        line-end   (fn [i] (or (str/index-of src "\n" i) n))
        ;; an attachment this block alone fills: a [ before it and a ] after, with
        ;; nothing but blanks between
        a     (loop [j (dec s)] (cond (neg? j) nil
                                      (#{\space \tab} (.charAt ^String src j)) (recur (dec j))
                                      (= \[ (.charAt ^String src j)) j))
        b     (loop [j e] (cond (>= j n) nil
                                (#{\space \tab} (.charAt ^String src j)) (recur (inc j))
                                (= \] (.charAt ^String src j)) (inc j)))
        [s e] (if (and a b)
                (let [alone? (and (blank-run? (subs src (line-start a) a))
                                  (blank-run? (subs src b (line-end b))))
                      ws     (count (take-while #{\space \tab} (reverse (subs src (line-start a) a))))
                      parent (get-in doc (vec (butlast k)))
                      in-head? (some (fn [h] (when (and (block? h) (= :h (first h)))
                                               ;; written within the head's line, after its text begins
                                               (when-let [[hs he] (::p/range (meta h))]
                                                 (<= (offset src hs) a (line-end (offset src he))))))
                                     (rest parent))
                      keeps? (and (not in-head?) (#{\@ \$ \`} (.charAt ^String src s)))]
                  [(if (or alone? keeps?) a (- a ws)) b])
                [s e])
        ls    (line-start s)
        le    (line-end e)]
    (if (and (blank-run? (subs src ls s)) (blank-run? (subs src e le)))
      [ls (min n (inc le))]
      [s e])))

(defn remove-cmd
  "Print the edit that removes the block at block path `k` of `f` in the workspace
  of folder `r` (@cli/remove); a key with no range, or an edit that fails the
  @cli/remove-check, is a usage error."
  [r f k]
  (let [dir (folder r)
        ws  (when dir (workspace dir))
        f   (str/replace f "\\" "/")
        k   (try (edn/read-string k) (catch Exception _ nil))
        doc (some #(when (= f (:path %)) %) ws)
        res (when doc (some #(when (= f (second (second %))) %) (a/resolve-workspace (mapv :doc ws))))
        rng (when (and res (vector? k) (seq k) (every? int? k)) (get (ranges res) k))]
    (if-not rng
      (fail usage)
      (let [src    (:src doc)
            [s e]  (removal src (:doc doc) k rng)
            after  (str (subs src 0 s) (subs src e))
            again  (into [:doc [:path f]] (rest (p/parse after)))]
        (if (not= again (without (:doc doc) k))
          (fail (str "medl: removing " (pr-str k) " from " f " would change more than that block"))
          (do (prn [{:path f :range [(position src s) (position src e)] :text ""}])
              0))))))

;; --- query -------------------------------------------------------------------

(defn- fresh-name
  "A document name for the imagined document of `medl query`: one that no
  document and no id of `docs` has (@cli/query-run)."
  [docs]
  (let [taken (set (concat (map #(a/basename (q/path %)) docs)
                           (for [d docs, b (q/blocks d), k (q/ids b)] (name k))))]
    (first (remove taken (map #(str "query" %) (cons "" (range)))))))

(defn query-cmd
  "Print the result that the query block `qs`, written as EDN, would hold as
  the only block of a new document at the root of folder `r` (@cli/query-run):
  resolved with the workspace of `r`, and never selected. Exit 1 when its
  expectation fails; a query that is not well-formed is a usage error."
  [r src]
  (let [dir (folder r)
        qb  (try (edn/read-string src) (catch Exception _ nil))]
    (if-not (and dir (block? qb) (= :query (first qb)))
      (fail usage)
      (let [docs   (mapv :doc (workspace dir))
            mine   (count docs)
            doc    [:doc [:path (str (fresh-name docs) ".medl")] qb]
            res    (a/resolve-workspace (conj docs doc))
            added  (get (qs/adds res #{mine}) [mine 2])]
        (if-not (= :result (ffirst added))
          (fail (str "medl: not a well-formed query: " src))
          (do (prn (first added))
              (if (some #(= [:report :error :expect :empty] %) added) 1 0)))))))

;; --- the command line ----------------------------------------------------------

(defn run
  "Run one `medl` command line; returns its exit status."
  [& args]
  (let [[cmd & more] args]
    (case [cmd (count more)]
      ["parse" 1]   (parse-cmd (first more))
      ["analyze" 1] (analyze-cmd (first more))
      ["query" 2]   (apply query-cmd more)
      ["rename" 5]  (apply rename-cmd more)
      ["remove" 3]  (apply remove-cmd more)
      ;; an editor's language client may add --stdio (@cli/lsp-run)
      ["lsp" 0]     (lsp/serve System/in System/out)
      ["lsp" 1]     (if (= "--stdio" (first more)) (lsp/serve System/in System/out) (fail usage))
      (fail usage))))

(defn -main
  "Run the command line and exit with its status, once what it wrote is out:
  the threads `parallel` leaves would otherwise keep a JVM or a native image
  alive."
  [& args]
  (let [code (apply run args)]
    (flush)
    (binding [*out* *err*] (flush))
    (System/exit code)))
