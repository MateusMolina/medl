;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns mutate
  "Mutation testing of the implementation against the conformance corpus:
  bb mutate [--since <rev>] [--jobs N] [--timeout ms] [--edn out.edn] [file …]

  Files default to every `src/**.clj`. With `--since`, only the top-level forms
  that `git diff <rev>` touches (the working tree included) are mutated.

  Each mutant runs in a fresh `bb`: it requires the corpus runner, loads the
  mutated file over its namespace and runs `medl.corpus-test` alone, since only
  the corpus counts towards coverage (@workflow/traceability); the
  implementation tests are not consulted. A mutant is
    :killed     a corpus case failed or errored, or the run timed out
    :invalid    the mutated file does not load
    :reached    it survived, and the corpus executes the mutated form
    :unreached  it survived, and no case executes the mutated form at all
  For a survivor a second run puts a probe in place of the mutated form, which
  records the corpus cases that reach it; the report names those cases'
  requirements. Diagnostic wording is not mutated: the specification fixes no
  message text.

  A report, not a check: it exits 0 unless a file's unmutated run fails."
  (:require [rewrite-clj.zip :as z]
            [rewrite-clj.node :as n]
            [babashka.process :as proc]
            [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.pprint :as pp]
            [medl.workflow :as wf]))

;; --- operators ---------------------------------------------------------------

(def ^:private swaps
  '{= not=, not= =, < <=, <= <, > >=, >= >, inc dec, dec inc, + -, - +,
    and or, or and, when when-not, when-not when, if if-not, if-not if,
    empty? seq, seq empty?, some? nil?, nil? some?,
    first last, last first, max min, min max, filter remove, remove filter,
    every? some, some every?, zero? pos?, pos? zero?,
    str/starts-with? str/ends-with?, str/ends-with? str/starts-with?,
    str/trim str/triml, str/triml str/trim, str/trimr str/trim,
    rest butlast, butlast rest, next butlast,
    take drop, drop take, take-while drop-while, drop-while take-while,
    subs str, conj (fn [c & _] c), assoc (fn [m & _] m), update (fn [m & _] m)})

(def ^:private probe-form '(medl-probe/hit))

(defn- sexpr [loc] (try (z/sexpr loc) (catch Exception _ ::none)))

(defn- head [loc] (when (= :list (z/tag loc)) (sexpr (z/down loc))))

(defn- under? [heads loc]
  (some #(contains? heads (head %)) (take-while some? (iterate z/up (z/up loc)))))

(defn- docstring? [loc]
  (and (contains? '#{defn defn- def defmacro defmulti} (some-> loc z/up head))
       (= 3 (count (take-while some? (iterate z/left loc))))))

(defn- in-vector? [loc] (= :vector (some-> loc z/up z/tag)))

(defn- prose? [s] (boolean (and (re-find #"\s" s) (re-find #"[A-Za-z]{2}" s))))

(defn- drop-cond-pair [cond-loc i]
  (let [kids (remove n/whitespace-or-comment? (n/children (z/node cond-loc)))
        kept (keep-indexed (fn [j k] (when-not (#{(+ 1 (* 2 i)) (+ 2 (* 2 i))} j) k)) kids)]
    (z/replace cond-loc (n/list-node (interpose (n/spaces 1) kept)))))

(defn- mutations-at
  "[{:desc :mutant :probe} …] for the node at `loc`: the mutant replaces the node
  (or its form), the probe replaces the expression the mutant changes."
  [loc]
  (let [t (z/tag loc) s (sexpr loc)]
    (cond
      (or (z/whitespace-or-comment? loc) (under? '#{ns comment} loc)) []

      (and (= t :token) (symbol? s) (nil? (z/left loc)) (contains? swaps s))
      [{:desc (str s " -> " (pr-str (swaps s)))
        :mutant (z/replace loc (n/coerce (swaps s)))
        :probe (z/replace (z/up loc) (n/coerce probe-form))}]

      (and (= t :token) (or (boolean? s) (integer? s)) (not (in-vector? loc)))
      (let [v (if (boolean? s) (not s) (inc s))]
        [{:desc (str s " -> " v) :mutant (z/replace loc (n/coerce v))
          :probe (z/replace loc (n/coerce probe-form))}])

      (and (= t :token) (string? s) (seq s) (not (prose? s)) (not (docstring? loc)))
      [{:desc (str (pr-str s) " -> \"\"") :mutant (z/replace loc (n/coerce ""))
        :probe (z/replace loc (n/coerce probe-form))}]

      (and (= t :list) (= 'not (head loc)) (= 2 (count (z/child-sexprs loc))))
      [{:desc "(not x) -> x" :mutant (z/replace loc (z/node (z/right (z/down loc))))
        :probe (z/replace loc (n/coerce probe-form))}]

      (and (= t :list) (= 'cond (head loc)))
      (let [tests (take-nth 2 (rest (iterate z/right (z/down loc))))
            kids (rest (z/child-sexprs loc))]
        (vec (for [i (range (quot (count kids) 2))
                   :let [test-loc (nth tests i)]
                   :when (not= :else (sexpr test-loc))]
               {:desc (str "drop cond clause " (pr-str (sexpr test-loc)))
                :mutant (drop-cond-pair loc i)
                :probe (z/replace test-loc (n/coerce probe-form))})))

      :else [])))

(defn- top-level-forms [src]
  (let [root (z/of-string src {:track-position? true})]
    (->> (iterate z/right root) (take-while some?)
         (remove z/whitespace-or-comment?))))

(defn- form-name [top]
  (when (= :list (z/tag top))
    (let [s (some-> top z/down z/right sexpr)] (when (symbol? s) s))))

(defn enumerate
  "Every mutant of `src` whose top-level form overlaps `lines` (a predicate on a
  1-based line number; nil: every form), each {:line :col :fn :desc :src :probe},
  the two sources as delays."
  [src lines]
  (vec
   (for [top (top-level-forms src)
         :let [[[l0] [l1]] (z/position-span top)]
         :when (or (nil? lines) (some lines (range l0 (inc l1))))
         :let [end (z/right top)]
         loc (take-while #(and (not (z/end? %)) (not= % end)) (iterate z/next top))
         :when (not= :uneval (z/tag loc))
         m (try (mutations-at loc) (catch Exception _ []))
         :let [[line col] (z/position loc)]]
     {:line line :col col :fn (form-name top) :desc (:desc m)
      :src (delay (z/root-string (:mutant m)))
      :probe (delay (z/root-string (:probe m)))})))

;; --- running -------------------------------------------------------------------

(def ^:private runner
  ;; The document and workspace runners call no `testing`: they are wrapped so
  ;; that a probe hit names its case, the case directory, as the indexer does.
  "(ns medl-probe) (def hits (atom #{})) (def phase (atom :load))
   (defn hit [& _]
     (swap! hits conj (or (first clojure.test/*testing-contexts*) @phase))
     (throw (ex-info \"medl-mutate-reached\" {})))
   (ns user)
   (require 'clojure.test 'medl.corpus-test)
   (doseq [v ['medl.corpus-test/run-document 'medl.corpus-test/run-workspace]
           :let [v (resolve v)] :when v]
     (alter-var-root v (fn [f] (fn [dir] (clojure.test/testing (.getName dir) (f dir))))))
   (try (load-file (first *command-line-args*))
        (catch Throwable e (prn @medl-probe/hits) (System/exit 3)))
   (reset! medl-probe/phase :unnamed)
   (let [r (binding [clojure.test/*test-out* (java.io.StringWriter.)]
             (clojure.test/run-tests 'medl.corpus-test))]
     (prn @medl-probe/hits)
     (System/exit (if (zero? (+ (:fail r) (:error r))) 0 1)))")

(defn- run-src
  "Run the corpus with `src` loaded in place of its file: {:exit 0|1|3|:timeout :hits #{…}}."
  [src timeout-ms]
  (let [tmp (str (fs/create-temp-file {:prefix "mutant" :suffix ".clj"}))]
    (spit tmp src)
    (try
      (let [p (proc/process {:out :string :err :string} "bb" "-e" runner tmp)
            r (deref p timeout-ms ::timeout)]
        (if (= r ::timeout)
          (do (proc/destroy-tree p) {:exit :timeout :hits #{}})
          {:exit (:exit r)
           :hits (or (try (edn/read-string (last (str/split-lines (:out r)))) (catch Exception _ nil)) #{})}))
      (finally (fs/delete-if-exists tmp)))))

(defn- classify [m timeout-ms]
  (let [{:keys [exit]} (run-src @(:src m) timeout-ms)]
    (case exit
      0 (let [{:keys [hits]} (run-src @(:probe m) timeout-ms)]
          (assoc m :outcome (if (seq hits) :reached :unreached) :reached-by hits))
      3 (assoc m :outcome :invalid)
      (assoc m :outcome :killed))))

(defn- pmap-n [n f xs]
  (let [q (java.util.concurrent.LinkedBlockingQueue. ^java.util.Collection (vec (map-indexed vector xs)))
        out (atom {})
        workers (doall (for [_ (range n)]
                         (future (loop []
                                   (when-let [[i x] (.poll q)]
                                     (swap! out assoc i (f x))
                                     (recur))))))]
    (run! deref workers)
    (mapv @out (range (count xs)))))

;; --- scope -------------------------------------------------------------------

(defn- changed-lines
  "The 1-based lines of `file` that differ from `rev`, as a set."
  [rev file]
  (let [diff (:out (proc/shell {:out :string :continue true} "git" "diff" "-U0" rev "--" file))]
    (into #{}
          (mapcat (fn [[_ start cnt]]
                    (let [s (parse-long start) c (if cnt (parse-long cnt) 1)]
                      (range s (+ s c)))))
          (re-seq #"(?m)^@@ -\S+ \+(\d+)(?:,(\d+))? @@" diff))))

(defn- requirements-of [contexts tests]
  (let [sat (into {} (map (juxt :id :satisfy)) tests)
        id  (fn [ctx] (when (string? ctx) (keyword (first (str/split ctx #" ")))))]
    (into (sorted-set) (comp (keep id) (mapcat sat)) contexts)))

;; --- report ------------------------------------------------------------------

(defn- report [results tests]
  (let [freq (frequencies (map :outcome results))
        k (get freq :killed 0) s (+ (get freq :reached 0) (get freq :unreached 0))]
    (println (str (count results) " mutants: " (get freq :killed 0) " killed, "
                  (get freq :reached 0) " reached and survived, "
                  (get freq :unreached 0) " unreached, " (get freq :invalid 0) " invalid"
                  (when (pos? (+ k s)) (format "; %.1f%% killed" (* 100.0 (/ k (+ k s)))))))
    (doseq [[o title] [[:unreached "no corpus case executes the mutated form"]
                       [:reached "the corpus executes the mutated form and does not notice"]]
            :let [xs (filter #(= o (:outcome %)) results)]
            :when (seq xs)]
      (println)
      (println (str "== " (name o) " (" (count xs) "): " title))
      (doseq [[[file f] ys] (sort-by (comp (juxt :file :line) first val) (group-by (juxt :file :fn) xs))]
        (println (str "  " file " " f))
        (doseq [y (sort-by (juxt :line :col) ys)]
          (let [reqs (requirements-of (:reached-by y) tests)]
            (println (str "    " (:line y) ":" (:col y) "  " (:desc y)
                          (when (= o :reached)
                            (str "   ← " (count (:reached-by y)) " case(s)"
                                 (when (contains? (:reached-by y) :load) ", at load")
                                 (when (contains? (:reached-by y) :unnamed) ", outside a named case")
                                 (when (seq reqs)
                                   (str ": " (str/join " " (map #(str "@" (namespace %) "/" (name %)) (take 4 reqs)))
                                        (when (> (count reqs) 4) " …")))))))))))))

(defn -main [& args]
  (let [opts (loop [[a b & more :as as] args, o {:files []}]
               (cond (empty? as) o
                     (#{"--since" "--jobs" "--timeout" "--edn"} a) (recur more (assoc o (keyword (subs a 2)) b))
                     :else (recur (rest as) (update o :files conj a))))
        files (if (seq (:files opts))
                (:files opts)
                (sort (map str (fs/glob "src" "**.clj"))))
        jobs (or (some-> (:jobs opts) parse-long) (max 1 (dec (.availableProcessors (Runtime/getRuntime)))))
        timeout (or (some-> (:timeout opts) parse-long) 8000)
        areas (:areas (edn/read-string (slurp "workflow.edn")))
        tests (wf/corpus-tests "." areas)
        ms (vec (for [file files
                      :let [lines (when-let [rev (:since opts)] (changed-lines rev file))]
                      :when (or (nil? lines) (seq lines))
                      m (enumerate (slurp file) lines)]
                  (assoc m :file file)))
        bad (remove #(zero? (:exit (run-src (slurp %) 60000))) (distinct (map :file ms)))]
    (when (seq bad)
      (binding [*out* *err*] (println "the corpus does not pass with these files loaded as they are:" (str/join " " bad)))
      (System/exit 2))
    (binding [*out* *err*] (println (count ms) "mutants," jobs "jobs"))
    (let [done (atom 0)
          results (pmap-n jobs (fn [m]
                                 (let [r (classify m timeout)]
                                   (when (zero? (mod (swap! done inc) 100))
                                     (binding [*out* *err*] (println @done "/" (count ms))))
                                   (dissoc r :src :probe)))
                          ms)]
      (when-let [out (:edn opts)] (spit out (with-out-str (pp/pprint results))))
      (report results tests)
      0)))
