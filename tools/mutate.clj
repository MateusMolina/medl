;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns mutate
  "Mutation testing of the implementation against the conformance corpus:
  bb mutate [--since <rev>] [--jobs N] [--timeout ms] [--edn out.edn] [file …]
  bb mutate --mutant '{:file … :fn … :desc … :form … :nth …}' [--timeout ms]

  Files default to every `src/**.clj` and `src/**.cljc`. With `--since`, only the top-level forms
  that `git diff <rev>` touches (the working tree included, line endings
  ignored, a file renamed since compared with its old path) are mutated.

  In a `.cljc` file, a form in the `:cljs` branch of a reader conditional is
  not mutated: under bb only the `:clj` branch runs, so no case could reach
  it. `bb test-cljs` checks the ClojureScript build against this one.

  Only the corpus counts towards coverage (@workflow/traceability): every run
  is a fresh `bb` that requires the corpus runner, loads a file over its
  namespace and runs `medl.corpus-test`; the implementation tests are not
  consulted.

  First, a coverage run per file wraps every form a mutant changes in a probe
  that records the corpus cases reaching it, and changes nothing they compute.
  A form that runs as the file loads, in a private `def`, is reached by the
  cases that reach the references to that `def`, where every reference can be
  probed. Each mutant then runs against the cases that reach its form alone
  (all of them when its form runs at load and no reference names them), the
  corpus tests fastest first, and stops at the first failure, or where a test
  has hung: when it reports nothing for five times the longest it went in the
  coverage run, plus 5 s. A mutant is
    :killed      a case it runs fails or errors
    :timeout     its run did not end, twice, the second time with twice the
                 time; it counts as killed, since a case hangs
    :invalid     the mutated file does not load
    :reached     it survived, and the corpus executes the mutated form
    :unreached   no case executes the mutated form, so it is not run
    :equivalent  `equivalents` records it as judged equivalent: it is not run,
                 and the score leaves it out
  A run in which no named case failed (a timeout, a hung test, a failure
  outside any case, or a `bb` that died with none reported, as one now and
  then does on a loaded machine) runs again; a failure the second time is a
  kill, even outside a case. The timeout of a whole run defaults to twice the
  slowest coverage run, plus 10 s. Where the coverage run of a file fails, its
  mutants run against the whole corpus, and a survivor gets a second run with
  a probe in place of its form.

  A mutant that can only change a message is not made: the specification fixes
  no message text, and the corpus compares none (`_`). That is prose in a
  string, and the arguments of `message-args`.

  Each result names its mutant by `:file`, `:fn` (the top-level form), `:desc`
  (the operator), `:form` (the expression it changes, or for a literal the call
  around it, whitespace collapsed, cut at 100 characters) and `:nth` (which of the mutants with those four it is, in
  the order of the file): a key that line numbers do not move.

  A report, not a check: it exits 0 unless a file's unmutated run fails.

  With `--mutant`, the one mutant that key names (as `--edn` writes it) runs
  against the whole corpus, as a check: it prints the outcome and exits 0 when
  the corpus kills the mutant, 1 when the mutant survives, and 2 when no
  mutant has that key, the corpus fails without it, or the mutated file does
  not load. CI runs it on a pull
  request that adds corpus cases for a surviving mutant."
  (:require [rewrite-clj.zip :as z]
            [rewrite-clj.node :as n]
            [babashka.process :as proc]
            [babashka.fs :as fs]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.pprint :as pp]
            [medl.workflow :as wf]))

(def ^:private equivalents
  "The mutants an audit judged equivalent, each {:file :fn :desc :form :nth
  :why}, the key a result names its mutant by (the file with `/`), and why the
  mutant computes what the original does on every input the code can receive."
  "tools/equivalent-mutants.edn")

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

(def ^:private message-args
  "Calls whose arguments only make a message, an error's or one written to
  standard error, by the 1-based positions of those arguments, or :all."
  '{ex-info #{1}, error-block #{2}, warn :all})

(def ^:private effects
  "Calls run for what they do, besides those whose name ends in `!`: deleting
  one asks whether the corpus notices what it does."
  '#{.append})

(def ^:private probe-form '(medl-probe/hit))

(defn- log [& xs] (binding [*out* *err*] (apply println xs)))

(defn- sexpr [loc] (try (z/sexpr loc) (catch Exception _ ::none)))

(defn- head [loc] (when (= :list (z/tag loc)) (sexpr (z/down loc))))

(defn- index [loc] (dec (count (take-while some? (iterate z/left loc)))))

(defn- children [loc] (take-while some? (iterate z/right (z/down loc))))

(defn- under? [heads loc]
  (some #(contains? heads (head %)) (take-while some? (iterate z/up (z/up loc)))))

(defn- in-message? [loc]
  (some (fn [[child parent]]
          (when-let [at (get message-args (head parent))]
            (or (= :all at) (contains? at (index child)))))
        (map vector (iterate z/up loc) (take-while some? (iterate z/up (z/up loc))))))

(defn- docstring? [loc]
  (and (contains? '#{defn defn- def defmacro defmulti} (some-> loc z/up head))
       (= 3 (count (take-while some? (iterate z/left loc))))))

(defn- in-vector? [loc] (= :vector (some-> loc z/up z/tag)))

(defn- prose? [s] (boolean (and (re-find #"\s" s) (re-find #"[A-Za-z]{2}" s))))

(defn- collapse
  "Source text `s` on one line, whitespace collapsed, cut at 100 characters."
  [s]
  (let [s (str/replace (str/trim s) #"\s+" " ")]
    (if (> (count s) 100) (str (subs s 0 99) "…") s)))

(defn- effect? [h]
  (and (symbol? h) (or (str/ends-with? (name h) "!") (contains? effects h))))

(defn- drop-pair
  "The list at `loc` without its children `j` and `j`+1, its head child 0."
  [loc j]
  (let [kids (remove n/whitespace-or-comment? (n/children (z/node loc)))
        kept (keep-indexed (fn [i k] (when-not (#{j (inc j)} i) k)) kids)]
    (z/replace loc (n/list-node (interpose (n/spaces 1) kept)))))

(defn- mutations-at
  "[{:desc :mutant :probe :site :shown} …] for the node at `loc`: the mutant
  replaces the node (or its form), the probe replaces the expression the mutant
  changes, which is the site, and `:shown`, when there, is what a report shows
  in its place."
  [loc]
  (let [t (z/tag loc) s (sexpr loc)
        at (fn [desc mutant site] {:desc desc :mutant mutant :site site
                                   :probe (z/replace site (n/coerce probe-form))})
        ;; a literal is shown in the call around it
        lit (fn [desc mutant]
              (assoc (at desc mutant loc)
                     :shown (or (first (filter #(= :list (z/tag %)) (take-while some? (iterate z/up (z/up loc))))) loc)))]
    (cond
      (or (z/whitespace-or-comment? loc) (under? '#{ns comment} loc) (in-message? loc)) []

      (and (= t :token) (symbol? s) (nil? (z/left loc)) (contains? swaps s))
      [(at (str s " -> " (pr-str (swaps s))) (z/replace loc (n/coerce (swaps s))) (z/up loc))]

      (and (= t :token) (or (boolean? s) (integer? s)) (not (in-vector? loc)))
      (let [v (if (boolean? s) (not s) (inc s))]
        [(lit (str s " -> " v) (z/replace loc (n/coerce v)))])

      (and (= t :token) (string? s) (seq s) (not (prose? s)) (not (docstring? loc)))
      [(lit (str (pr-str s) " -> \"\"") (z/replace loc (n/coerce "")))]

      ;; a character becomes one no text holds
      (and (= t :token) (char? s) (not= s (char 0)))
      [(lit (str (z/string loc) " -> \\u0000") (z/replace loc (n/token-node (char 0) "\\u0000")))]

      ;; a regular expression becomes one that matches nothing
      (= t :regex)
      [(lit (str (z/string loc) " -> #\"(?!)\"") (z/replace loc (n/regex-node "(?!)")))]

      (and (= t :list) (= 'not (head loc)) (= 2 (count (z/child-sexprs loc))))
      [(at "(not x) -> x" (z/replace loc (z/node (z/right (z/down loc)))) loc)]

      ;; a call run for what it does is deleted
      (and (= t :list) (effect? (head loc)))
      [(at (str "(" (head loc) " …) -> nil") (z/replace loc (n/token-node nil)) loc)]

      (and (= t :list) (= 'cond (head loc)))
      (let [kids (vec (children loc))]
        (vec (for [j (range 1 (dec (count kids)) 2)
                   :let [test-loc (kids j)]
                   :when (not= :else (sexpr test-loc))]
               (at (str "drop cond clause " (collapse (z/string test-loc))) (drop-pair loc j) test-loc))))

      ;; a `case` clause is dropped; it matters only where its result runs
      (and (= t :list) (= 'case (head loc)))
      (let [kids (vec (children loc))]
        (vec (for [j (range 2 (dec (count kids)) 2)]
               (at (str "drop case clause " (collapse (z/string (kids j)))) (drop-pair loc j) (kids (inc j))))))

      :else [])))

;; --- sites ---------------------------------------------------------------------

(def ^:private threading '#{-> ->> some-> some->> cond-> cond->> as-> doto ..})

(def ^:private binders
  "Forms whose vector child binds names, so a name there is no reference."
  '#{let loop for doseq dotimes binding when-let if-let when-some if-some when-first
     letfn fn fn* defn defn- defmacro with-open with-redefs with-local-vars})

(defn- quoted? [loc]
  (or (contains? #{:quote :syntax-quote} (z/tag loc)) (= 'quote (head loc))))

(defn- case-constant?
  "Is `child` a test constant of the `case` form `parent`?"
  [child parent]
  (and (= 'case (head parent))
       (let [i (index child)
             n (count (children parent))]
         (and (>= i 2) (even? i) (not (and (odd? n) (= i (dec n))))))))

(defn- site
  "The form the coverage probe wraps for a mutant whose site is `loc`: `loc`
  itself, or an enclosing form where wrapping `loc` would change what the code
  does (in a quoted form or a `case` constant, at any depth, or a step of a
  threading macro). The enclosing form runs whenever `loc` does, so the cases
  it records are a superset of those that reach the mutated form."
  [loc]
  (let [up (z/up loc)
        literal (some (fn [[c p]] (when (or (quoted? p) (case-constant? c p)) p))
                      (map vector (iterate z/up loc) (take-while some? (iterate z/up up))))]
    (cond
      (nil? up) loc
      literal (site literal)
      (= :meta (z/tag up)) (site up)
      (and (contains? threading (head up)) (not= 1 (index loc))) (site up)
      :else loc)))

(defn- line-starts [^String src]
  (vec (cons 0 (keep-indexed (fn [i c] (when (= c \newline) (inc i))) src))))

(defn- span
  "The offsets [start end) in the source of the node at `loc`."
  [starts loc]
  (let [[[r0 c0] [r1 c1]] (z/position-span loc)]
    [(+ (starts (dec r0)) (dec c0)) (+ (starts (dec r1)) (dec c1))]))

(defn- instrument
  "`src` with the span of every site wrapped as `(do (medl-probe/hit id) …)`;
  `ids` maps each span to its id."
  [^String src ids]
  (let [inserts (for [[[s e] id] ids
                      x [[s 0 (- e s) (str "(do (medl-probe/hit " id ") ")]
                         [e 1 (- e s) ")"]]]
                  x)
        ;; inserted from the end; at one offset, this order leaves inner closes
        ;; before outer ones, and outer opens before inner ones
        ordered (sort-by (fn [[off kind len]] [(- off) kind (if (zero? kind) len (- len))]) inserts)
        sb (StringBuilder. src)]
    (doseq [[off _ _ text] ordered] (.insert sb (int off) ^String text))
    (str sb)))

;; --- mutants -------------------------------------------------------------------

(defn- top-level-forms [src]
  (let [root (z/of-string src {:track-position? true})]
    (->> (iterate z/right root) (take-while some?)
         (remove z/whitespace-or-comment?))))

(defn- form-name [top]
  (when (= :list (z/tag top))
    (let [s (some-> top z/down z/right sexpr)] (when (symbol? s) s))))

(defn- private-def
  "The name of the private `def` the top-level form `top` is, or nil."
  [top]
  (when (= 'def (head top))
    (let [s (some-> top z/down z/right sexpr)]
      (when (and (symbol? s) (:private (meta s))) s))))

(defn- locs [top]
  (let [end (z/right top)]
    (take-while #(and (not (z/end? %)) (not= % end)) (iterate z/next top))))

(defn- cljs-branch?
  "Is `loc` in the `:cljs` branch of a reader conditional, `#?(… :cljs x)` or
  `#?@(… :cljs [x])`?"
  [loc]
  (loop [l loc]
    (when-let [up (z/up l)]
      (if (and (= :list (z/tag up)) (some-> (z/up up) z/tag (= :reader-macro))
               (some-> (z/left l) z/sexpr (= :cljs)))
        true
        (recur up)))))

(defn- reference?
  "Is the symbol at `loc` a reference a probe can wrap: evaluated, in no quoted
  form, and in no binding vector?"
  [loc]
  (let [up (z/up loc)]
    (and up
         (not (some quoted? (take-while some? (iterate z/up up))))
         (case (z/tag up)
           (:list :map :set :fn) true
           :vector (not (contains? binders (some-> up z/up head)))
           false))))

(defn def-references
  "For each private `def` of `src`, the spans of the sites that wrap its
  references, or :unknown when one of them cannot be probed."
  [src]
  (let [starts (line-starts src)
        tops (vec (top-level-forms src))
        defs (into {} (keep (fn [t] (when-let [nm (private-def t)] [nm t])) tops))]
    (into {}
          (for [[nm own] defs
                :let [refs (for [t tops :when (not= t own)
                                 loc (locs t)
                                 :when (and (= :token (z/tag loc)) (= nm (sexpr loc)))]
                             loc)]]
            [nm (if (every? reference? refs)
                  (vec (distinct (map #(span starts (site %)) refs)))
                  :unknown)]))))

(defn enumerate
  "Every mutant of `src` whose top-level form overlaps `lines` (a predicate on a
  1-based line number; nil: every form), each {:line :col :fn :desc :form :nth
  :src :probe :span :def}: the two sources as delays, `:span` its site's
  (`site`), and `:def` the private `def` it is in."
  [src lines]
  (let [starts (line-starts src)
        ms (for [top (top-level-forms src)
                 :let [[[l0] [l1]] (z/position-span top)]
                 :when (or (nil? lines) (some lines (range l0 (inc l1))))
                 loc (locs top)
                 :when (not= :uneval (z/tag loc))
                 :when (not (cljs-branch? loc))
                 m (try (mutations-at loc) (catch Exception _ []))
                 :let [[line col] (z/position loc)]]
             {:line line :col col :fn (form-name top) :desc (:desc m)
              :form (collapse (z/string (or (:shown m) (:site m))))
              :def (private-def top)
              :span (span starts (site (:site m)))
              :src (delay (z/root-string (:mutant m)))
              :probe (delay (z/root-string (:probe m)))})]
    ;; number the mutants that share a key, in the order of the file
    (first (reduce (fn [[out seen] m]
                     (let [k [(:fn m) (:desc m) (:form m)]]
                       [(conj out (assoc m :nth (get seen k 0))) (update seen k (fnil inc 0))]))
                   [[] {}] ms))))

(defn- key-of [m]
  [(str/replace (str (:file m)) "\\" "/") (:fn m) (:desc m) (:form m) (:nth m)])

;; --- running -------------------------------------------------------------------

(def ^:private runner
  ;; bb -e runner <file> <options.edn>, options {:sel :fail-fast :order :limits}.
  ;; The probe records [id case] without changing anything, or, called with no
  ;; id, [:probe case] and throws. The document and workspace runners call no
  ;; `testing`: they are wrapped so that a probe names their case, the case
  ;; directory, as the indexer does. A selection keeps the cases it names, and
  ;; the case directories they are in. The corpus tests run in `:order`, names
  ;; it leaves out first. A watchdog stops a test that reports nothing for
  ;; longer than its `:limits` allows (exit 4): a hung case. The last line
  ;; printed is an EDN map: {:seen :times :gaps}, the time each test took and
  ;; the longest it went without reporting, {:failed case} where a failure
  ;; stopped it, or {:hung test}.
  "(ns medl-probe)
   (def seen (atom #{})) (def phase (atom :load))
   (defn- ctx [] (or (first clojure.test/*testing-contexts*) @phase))
   (defn hit
     ([] (swap! seen conj [:probe (ctx)]) (throw (ex-info \"medl-mutate-reached\" {})))
     ([id] (let [k [id (ctx)]] (when-not (contains? @seen k) (swap! seen conj k))) nil))
   (ns user)
   (require 'clojure.test 'clojure.edn 'clojure.string 'medl.corpus-test)
   (let [[file opts-file] *command-line-args*
         {:keys [sel fail-fast order limits]} (clojure.edn/read-string (slurp opts-file))
         current (atom nil) last-report (atom (System/currentTimeMillis)) gaps (atom {})
         dirs (set (map #(first (clojure.string/split % #\"[ /]\")) sel))]
     (doseq [v ['medl.corpus-test/run-document 'medl.corpus-test/run-workspace]
             :let [v (resolve v)] :when v]
       (alter-var-root v (fn [f] (fn [dir] (when (or (nil? sel) (contains? dirs (.getName dir)))
                                             (clojure.test/testing (.getName dir) (f dir)))))))
     (when sel
       (alter-var-root (resolve 'medl.corpus-test/read-cases)
         (fn [f] (fn [file]
                   (let [d (.. file getParentFile getName)
                         keep (fn [cs] (filterv #(contains? sel (str d \"/\" (:name %))) cs))
                         x (f file)]
                     (if (map? x) (update x :cases keep) (keep x)))))))
     ;; `report`, not `do-report`: an error thrown in a test outside an `is`
     ;; reaches only `report`
     (alter-var-root #'clojure.test/report
       (fn [f] (fn [m]
                 (let [now (System/currentTimeMillis)]
                   (when-let [c @current] (swap! gaps update c (fnil max 0) (- now @last-report)))
                   (reset! last-report now))
                 (when (and fail-fast (#{:fail :error} (:type m)))
                   (prn {:failed (first clojure.test/*testing-contexts*)})
                   (System/exit 1))
                 (f m))))
     (when limits
       (future (loop []
                 (Thread/sleep 100)
                 (let [c @current]
                   (when (and c (> (- (System/currentTimeMillis) @last-report) (get limits c 60000)))
                     (prn {:hung c})
                     (System/exit 4)))
                 (recur))))
     (try (load-file file)
          (catch Throwable e (prn {:seen @medl-probe/seen}) (System/exit 3)))
     (reset! medl-probe/phase :unnamed)
     (let [rank (zipmap order (range))
           vars (->> (vals (ns-interns 'medl.corpus-test))
                     (filter (comp :test meta))
                     (sort-by (fn [v] (let [nm (str (:name (meta v)))] [(get rank nm -1) nm]))))
           times (atom {})
           r (binding [clojure.test/*test-out* (java.io.StringWriter.)
                       clojure.test/*report-counters* (ref clojure.test/*initial-report-counters*)]
               (doseq [v vars
                       :let [nm (str (:name (meta v)))]]
                 (let [t (System/currentTimeMillis)]
                   (reset! last-report t)
                   (reset! current nm)
                   (clojure.test/test-vars [v])
                   (let [end (System/currentTimeMillis)]
                     ;; the stretch after its last report is the test's too
                     (swap! gaps update nm (fnil max 0) (- end @last-report))
                     (reset! current nil)
                     (swap! times assoc nm (- end t)))))
               @clojure.test/*report-counters*)]
       (prn {:seen @medl-probe/seen :times @times :gaps @gaps})
       (System/exit (if (zero? (+ (:fail r) (:error r))) 0 1))))")

(defn- run-src
  "Run the corpus with `src` loaded in place of its file: against the cases
  `sel` names (nil: every case), its tests in `order`, and stopping at the
  first failure when `fail-fast`, and at a test that reports nothing for longer
  than `limits` gives it. {:exit 0|1|3|4|:timeout :ms elapsed :seen #{[id case]
  …} :times {test ms} :gaps {test ms}}, and `:failed`, the case that failed
  first, where that stopped it."
  [src timeout-ms & {:keys [sel fail-fast order limits]}]
  (let [tmp (str (fs/create-temp-file {:prefix "mutant" :suffix ".cljc"}))
        opts (str (fs/create-temp-file {:prefix "mutant" :suffix ".edn"}))
        t0 (System/currentTimeMillis)]
    (spit tmp src)
    (spit opts (pr-str {:sel (some-> sel set) :fail-fast fail-fast :order order :limits limits}))
    (try
      (let [p (proc/process {:out :string :err :string} "bb" "-e" runner tmp opts)
            r (deref p timeout-ms ::timeout)
            ms (- (System/currentTimeMillis) t0)]
        (if (= r ::timeout)
          (do (proc/destroy-tree p) {:exit :timeout :ms ms :seen #{}})
          (let [out (try (edn/read-string (last (str/split-lines (:out r)))) (catch Exception _ nil))]
            (merge {:seen #{}} (when (map? out) out) {:exit (:exit r) :ms ms}))))
      (finally
        (fs/delete-if-exists tmp)
        (fs/delete-if-exists opts)))))

(defn- outcome
  "A run's outcome: `:retry` where no named case failed: a timeout, a hung
  test, a failure outside any case, or a `bb` that died with none reported,
  as one does now and then on a loaded machine."
  [{:keys [exit failed]}]
  (cond (= 0 exit) :reached
        (= 3 exit) :invalid
        failed :killed
        :else :retry))

(defn- cases-of
  "The cases that reach mutant `m`'s form, from the coverage `c` of its file:
  where the form runs at load, those that reach the references to its `def`."
  [m c]
  (let [cases (get (:cov c) (:site m) #{})
        refs (get (:def-cases c) (:def m))]
    (if (and (contains? cases :load) refs) refs cases)))

(defn- classify
  "Run mutant `m` with the coverage `c` of its file: its tests in `:order`, each
  stopped past `limits`, against the cases that reach its form. Without a
  coverage map, the whole corpus runs and a survivor's probe finds them."
  [m c limits timeout-ms]
  (let [run (fn [sel] (run-src @(:src m) timeout-ms :sel sel :fail-fast true :order (:order c) :limits limits))
        killed-by (fn [m r] (cond-> (assoc m :run-exit (:exit r))
                              (:failed r) (assoc :killed-by (:failed r))
                              (:hung r) (assoc :hung-in (:hung r))))]
    (if (:cov c)
      (let [cases (cases-of m c)]
        (if (empty? cases)
          (assoc m :outcome :unreached :reached-by #{})
          (let [r (run (when-not (some keyword? cases) cases))]
            (killed-by (assoc m :outcome (outcome r) :reached-by cases) r))))
      (let [r (run nil)
            o (outcome r)]
        (if (= :reached o)
          (let [hits (set (keep (fn [[id c]] (when (= :probe id) c)) (:seen (run-src @(:probe m) timeout-ms))))]
            (assoc m :outcome (if (seq hits) :reached :unreached) :reached-by hits))
          (killed-by (assoc m :outcome o) r))))))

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

(defn- order-of [r] (mapv key (sort-by val (:times r))))

(defn- limits-of [r] (update-vals (:gaps r) #(+ 5000 (* 5 %))))

(defn- coverage
  "The coverage run of `file` for its mutants `ms`: {:cov {id #{case …}} :ms
  :ids {span id} :def-cases {def #{case …}} :order :limits}. `:def-cases` holds
  the cases that reach the references of each private `def` whose references
  can all be probed; `:order` the corpus tests fastest first, so that a mutant
  a fast test kills stops before the slow ones run; `:limits` how long each
  test may go without reporting: five times the longest it went, plus 5 s.
  {:fallback true :ms :order :limits} when the instrumented file does not pass,
  or {:bad true} when the file as it is does not."
  [file ms]
  (let [src (slurp file)
        refs (select-keys (into {} (remove (comp #{:unknown} val)) (def-references src))
                          (keep :def ms))
        ids (zipmap (distinct (concat (map :span ms) (mapcat val refs))) (range))
        ;; three tries: a loaded machine fails a run now and then
        run (fn [s]
              (loop [k 1]
                (let [r (run-src s 600000 :fail-fast true)]
                  (if (or (zero? (:exit r)) (= 3 k))
                    r
                    (do (log (str file ": a run of the corpus failed, at " (pr-str (:failed r)) "; trying again"))
                        (recur (inc k)))))))
        r (run (instrument src ids))]
    (if (zero? (:exit r))
      (let [cov (reduce (fn [m [id c]] (if (integer? id) (update m id (fnil conj #{}) c) m)) {} (:seen r))]
        {:ids ids :ms (:ms r) :order (order-of r) :limits (limits-of r) :cov cov
         :def-cases (update-vals refs (fn [spans] (into #{} (mapcat #(get cov (ids %))) spans)))})
      (let [plain (run src)]
        (if (zero? (:exit plain))
          {:fallback true :ms (:ms plain) :order (order-of plain) :limits (limits-of plain)}
          {:bad true})))))

;; --- scope -------------------------------------------------------------------

(defn- renamed-from
  "The path `file` had at `rev`, when git finds it renamed since, else nil."
  [rev file]
  (some (fn [line] (let [[st from to] (str/split line #"\t")]
                     (when (and (str/starts-with? st "R") (= to (str (fs/normalize file)))) from)))
        (str/split-lines (:out (proc/shell {:out :string :continue true} "git" "diff" "-M" "--name-status" rev)))))

(defn- changed-lines
  "The 1-based lines of `file` that differ from `rev`, line endings aside, as a
  set; a file renamed since is compared with its old path."
  [rev file]
  (let [paths (cons (str file) (some-> (renamed-from rev file) list))
        diff (:out (apply proc/shell {:out :string :continue true} "git" "diff" "-U0" "-M" "--ignore-cr-at-eol" rev "--" paths))]
    (into #{}
          (mapcat (fn [[_ start cnt]]
                    (let [s (parse-long start) c (if cnt (parse-long cnt) 1)]
                      (range s (+ s c)))))
          (re-seq #"(?m)^@@ -\S+ \+(\d+)(?:,(\d+))? @@" diff))))

(defn- requirements-of [contexts tests]
  (let [sat (into {} (map (juxt :id :satisfy)) tests)
        id  (fn [ctx] (when (string? ctx) (keyword (first (str/split ctx #" ")))))]
    (into (sorted-set) (comp (keep id) (mapcat sat)) contexts)))

(defn- read-equivalents []
  (if (fs/exists? equivalents)
    (into {} (map (fn [e] [((juxt :file :fn :desc :form :nth) e) e])) (edn/read-string (slurp equivalents)))
    {}))

;; --- report ------------------------------------------------------------------

(defn- report [results tests]
  (let [freq (frequencies (map :outcome results))
        t (get freq :timeout 0)
        k (+ (get freq :killed 0) t) s (+ (get freq :reached 0) (get freq :unreached 0))]
    (println (str (count results) " mutants: " k " killed"
                  (when (pos? t) (str " (" t " by a timeout)")) ", "
                  (get freq :reached 0) " reached and survived, "
                  (get freq :unreached 0) " unreached, " (get freq :invalid 0) " invalid, "
                  (get freq :equivalent 0) " judged equivalent"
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
            (println (str "    " (:line y) ":" (:col y) "  " (:desc y) "  in " (:form y)
                          (when (= o :reached)
                            (str "   ← " (count (:reached-by y)) " case(s)"
                                 (when (contains? (:reached-by y) :load) ", at load")
                                 (when (contains? (:reached-by y) :unnamed) ", outside a named case")
                                 (when (seq reqs)
                                   (str ": " (str/join " " (map #(str "@" (namespace %) "/" (name %)) (take 4 reqs)))
                                        (when (> (count reqs) 4) " …")))))))))))))

(defn- check-mutant
  "Run the mutant `k` names against the whole corpus: 0 killed, 1 survived, 2
  no such mutant, a corpus that fails unmutated, or invalid."
  [k timeout-ms]
  (let [file (str/replace (str (:file k)) "\\" "/")
        m (when (fs/regular-file? file)
            (some #(when (= (key-of (assoc % :file file)) (key-of k)) %) (enumerate (slurp file) nil)))]
    (cond
      (not m)
      (do (log "no mutant has the key" (pr-str k)) 2)

      (not= 0 (:exit (run-src (slurp file) (* 2 timeout-ms))))
      (do (log "the corpus does not pass with" file "unmutated, so it cannot judge a mutant") 2)

      :else
      (let [run #(run-src @(:src m) (* % timeout-ms) :fail-fast true)
            r (let [r (run 1)] (if (= :retry (outcome r)) (run 2) r))
            o (case (outcome r) :retry (if (= :timeout (:exit r)) :timeout :killed) (outcome r))]
        (prn (cond-> {:outcome o} (:failed r) (assoc :killed-by (:failed r))))
        (case o (:killed :timeout) 0 :reached 1 2)))))

(defn -main [& args]
  (let [opts (loop [[a b & more :as as] args, o {:files []}]
               (cond (empty? as) o
                     (#{"--since" "--jobs" "--timeout" "--edn" "--mutant"} a) (recur more (assoc o (keyword (subs a 2)) b))
                     :else (recur (rest as) (update o :files conj a))))
        _ (when-let [k (:mutant opts)]
            (System/exit (check-mutant (edn/read-string k) (or (some-> (:timeout opts) parse-long) 600000))))
        files (if (seq (:files opts))
                (:files opts)
                (sort (map str (fs/glob "src" "**.{clj,cljc}"))))
        jobs (or (some-> (:jobs opts) parse-long) (max 1 (dec (.availableProcessors (Runtime/getRuntime)))))
        areas (:areas (edn/read-string (slurp "workflow.edn")))
        tests (wf/corpus-tests "." areas)
        judged (read-equivalents)
        all (vec (for [file files
                       :let [lines (when-let [rev (:since opts)] (changed-lines rev file))]
                       :when (or (nil? lines) (seq lines))
                       m (enumerate (slurp file) lines)]
                   (assoc m :file file)))
        ;; an entry no mutant of a top-level form this run mutates matches is stale
        in-scope (set (map (juxt #(str/replace (:file %) "\\" "/") :fn) all))
        matched (set (keep #(when (judged (key-of %)) (key-of %)) all))
        stale (remove #(or (matched %) (not (in-scope (subvec % 0 2)))) (keys judged))
        _ (doseq [s stale] (log "stale in" equivalents ": no mutant" (pr-str s)))
        equivalent (filterv #(judged (key-of %)) all)
        ms (filterv #(not (judged (key-of %))) all)
        by-file (group-by :file ms)
        covs (zipmap (keys by-file) (pmap-n jobs (fn [[f fms]] (coverage f fms)) by-file))
        bad (keep (fn [[f c]] (when (:bad c) f)) covs)]
    (when (seq bad)
      (log "the corpus does not pass with these files loaded as they are:" (str/join " " bad))
      (System/exit 2))
    (doseq [[f c] covs]
      (log (str f ": " (if (:fallback c)
                         "the instrumented file does not pass; its mutants run against the whole corpus"
                         (str (count (:ids c)) " sites, " (count (:cov c)) " reached"))
                ", " (quot (:ms c) 1000) " s")))
    (let [timeout (or (some-> (:timeout opts) parse-long)
                      (+ 10000 (* 2 (reduce max 0 (map :ms (vals covs))))))
          ms (vec (map-indexed (fn [i m] (let [{:keys [ids]} (covs (:file m))]
                                           (cond-> (assoc m :n i) ids (assoc :site (ids (:span m))))))
                               ms))
          ;; the second try gives every limit twice the time
          run (fn [m k] (let [c (covs (:file m))]
                          (classify m c (update-vals (:limits c) #(* k %)) (* k timeout))))
          _ (log (count ms) "mutants," jobs "jobs, a timeout of" (quot timeout 1000) "s;"
                 (count equivalent) "judged equivalent, not run")
          done (atom 0)
          first-pass (pmap-n jobs (fn [m]
                                    (let [r (run m 1)]
                                      (when (zero? (mod (swap! done inc) 100))
                                        (log @done "/" (count ms)))
                                      r))
                             ms)
          retry (filterv #(= :retry (:outcome %)) first-pass)
          _ (when (seq retry)
              (log (count retry) "failed no named case; running them again, with" (quot (* 2 timeout) 1000) "s"))
          again (zipmap (map :n retry)
                        (pmap-n (min jobs (count retry))
                                (fn [m] (let [r (run m 2)]
                                          ;; twice: a hang is a timeout, a failure outside a case a kill
                                          (cond-> r (= :retry (:outcome r))
                                            (assoc :outcome (if (#{:timeout 4} (:run-exit r)) :timeout :killed)))))
                                retry))
          clean #(dissoc % :src :probe :span :site :n :run-exit :def)
          results (into (mapv (fn [m] (clean (get again (:n m) m))) first-pass)
                        (map #(clean (assoc % :outcome :equivalent :why (:why (judged (key-of %)))))) equivalent)]
      (when-let [out (:edn opts)] (spit out (with-out-str (pp/pprint results))))
      (report results tests)
      0)))
