;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns sim.workflow-sim
  "Fault-injection and stochastic scalability simulator for medl's specification
  workflow (workflow/workflow.medl) under concurrent pull requests.

  Builds synthetic repositories under `target/sim/` with the same layout as
  medl and runs the real checks from `medl.workflow` against them."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.pprint :as pprint]
            [clojure.set :as set]
            [clojure.string :as str]
            [medl.workflow :as wf])
  (:import [java.io File RandomAccessFile StringWriter]
           [java.util Random]))

;; --- constants & synthetic repo templates ----------------------------------

(def ^:private sim-root "target/sim")

(def ^:private synthetic-workflow-edn
  "{:areas {:spec [\"spec/*.medl\"]
         :test [\"test/corpus/**\"]
         :inspection [\"test/inspections.medl\" \"test/inspections/**/*.medl\"]
         :state [\"test/state/**/*.edn\"]
         :escalation [\"escalations/*.medl\"]
         :impl [\"src/**\"]
         :docs [\"README.md\" \"docs/**\"]}
 :indexer \"bb tools/index.clj\"
 :index \"test/index.medl\"}
")

(def ^:private synthetic-indexer-clj
  "(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.string :as str])
(import '[java.security MessageDigest])

(defn canon [x]
  (cond
    (nil? x) \"nil\"
    (boolean? x) (if x \"true\" \"false\")
    (string? x) (pr-str x)
    (keyword? x) (str x)
    (symbol? x) (str x)
    (number? x) (pr-str x)
    (vector? x) (str \"[\" (str/join \" \" (map canon x)) \"]\")
    (map? x) (let [ps (sort-by first (for [[k v] x] [(canon k) (canon v)]))]
               (str \"{\" (str/join \" \" (map (fn [[k v]] (str k \" \" v)) ps)) \"}\"))
    (set? x) (str \"#{\" (str/join \" \" (sort (map canon x))) \"}\")
    :else (pr-str x)))

(defn sha256 [^String s]
  (let [md (MessageDigest/getInstance \"SHA-256\")]
    (.update md (.getBytes s \"UTF-8\"))
    (apply str (map #(format \"%02x\" (bit-and 0xff %)) (.digest md)))))

(let [dir (io/file \"test/corpus\")]
  (when (.exists dir)
    (doseq [f (->> (file-seq dir)
                   (filter #(and (.isFile %) (str/ends-with? (.getName %) \".edn\")))
                   (sort-by #(.getPath %)))]
      (let [c (edn/read-string (slurp f))
            nm (name (:name c))
            digest (str \"sha256:\" (sha256 (canon (dissoc c :name :satisfy))))
            sats (for [r (:satisfy c)]
                   (str \" [:satisfy @\" (namespace r) \"/\" (name r) \"]\"))]
        (println (str \"[:test [#\" nm \"] [:digest \" (pr-str digest) \"]\" (apply str sats) \"]\"))))))
")

(def ^:private clean-git-env
  (dissoc (into {} (System/getenv)) "GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE"))

;; --- filesystem & git helpers ----------------------------------------------

(defn- delete-tree! [^File f]
  (when (.exists f)
    (when (.isDirectory f)
      (doseq [c (.listFiles f)] (delete-tree! c)))
    (.delete f)))

(defn- write-file! [repo rel content]
  (let [f (io/file repo rel)]
    (io/make-parents f)
    (spit f content)
    f))

(defn- delete-file! [repo rel]
  (let [f (io/file repo rel)]
    (when (.exists f) (.delete f))))

(defn- git-raw [repo & args]
  (apply sh/sh "git" (concat args [:dir (str repo) :env clean-git-env])))

(defn- git! [repo & args]
  (let [{:keys [exit out err]} (apply git-raw repo args)]
    (when-not (zero? exit)
      (throw (ex-info (str "git " (str/join " " args) " failed (" exit "): " err)
                      {:exit exit :out out :err err :args args})))
    (str/trim out)))

(defn- head-sha [repo]
  (git! repo "rev-parse" "HEAD"))

(defn- merge-base [repo a b]
  (git! repo "merge-base" a b))

(defn- commit-all! [repo msg]
  (git! repo "add" "-A" "--" ".")
  (git! repo "commit" "-q" "--allow-empty" "--no-verify" "-m" msg)
  (head-sha repo))

(defn- unmerged-files [repo]
  (let [out (git! repo "diff" "--name-only" "--diff-filter=U")]
    (vec (remove str/blank? (str/split-lines out)))))

(defn- now-ms []
  (/ (double (System/nanoTime)) 1e6))

;; --- real medl.workflow check runners --------------------------------------

(defn- parse-report-lines [text]
  (->> (str/split-lines (str text))
       (remove str/blank?)
       vec))

(defn- extract-rules [lines]
  (vec (keep #(second (re-find #"@workflow/([a-z0-9-]+)" %)) lines)))

(defn run-check-change
  "Run real `medl.workflow/check-change-cmd` in `repo`."
  [repo {:keys [base head message]}]
  (let [t0 (now-ms)
        out (StringWriter.)
        err (StringWriter.)
        args (cond-> []
               base (conj "--base" base)
               head (conj "--head" head)
               message (conj "--message" message))
        exit (sh/with-sh-dir (str repo)
               (binding [*out* out *err* err]
                 (apply wf/check-change-cmd args)))
        elapsed (- (now-ms) t0)
        lines (parse-report-lines (str err))]
    {:exit exit
     :ok? (zero? exit)
     :lines lines
     :rules (mapv keyword (extract-rules lines))
     :ms elapsed}))

(defn run-check-commit
  "Run real `medl.workflow/check-commit` (the local commit-msg hook) in `repo`."
  [repo message]
  (let [t0 (now-ms)
        msg-file (io/file repo ".git" "SIM_COMMIT_MSG")
        _ (spit msg-file message)
        out (StringWriter.)
        err (StringWriter.)
        exit (sh/with-sh-dir (str repo)
               (binding [*out* out *err* err]
                 ;; the commit-msg hook of the workflow under study (7447fc2);
                 ;; it left the tooling in cee9482, so the study reproduces there
                 (if-let [check-commit (resolve 'medl.workflow/check-commit)]
                   (check-commit (.getAbsolutePath msg-file))
                   (throw (ex-info "the local-hook scenarios need the workflow tooling of 7447fc2: git worktree add ../medl-study 7447fc2" {})))))
        elapsed (- (now-ms) t0)
        lines (parse-report-lines (str err))]
    {:exit exit
     :ok? (zero? exit)
     :lines lines
     :rules (mapv keyword (extract-rules lines))
     :ms elapsed}))

(defn run-check-complete
  "Run real `medl.workflow/check-complete-cmd` in `repo`."
  [repo]
  (let [t0 (now-ms)
        out (StringWriter.)
        err (StringWriter.)
        exit (sh/with-sh-dir (str repo)
               (binding [*out* out *err* err]
                 (wf/check-complete-cmd)))
        elapsed (- (now-ms) t0)
        lines (parse-report-lines (str out))]
    {:exit exit
     :ok? (zero? exit)
     :lines lines
     :rules (mapv keyword (extract-rules lines))
     :ms elapsed}))

(defn run-check-complete-edn
  "Run real `medl.workflow/check-complete-cmd --edn` in `repo`."
  [repo]
  (let [t0 (now-ms)
        out (StringWriter.)
        err (StringWriter.)
        exit (sh/with-sh-dir (str repo)
               (binding [*out* out *err* err]
                 (wf/check-complete-cmd "--edn")))
        elapsed (- (now-ms) t0)
        data (edn/read-string (str out))]
    {:exit exit
     :ok? (zero? exit)
     :violations data
     :ms elapsed}))

(defn run-trace
  "Run real `medl.workflow/trace-cmd` in `repo`."
  [repo]
  (let [t0 (now-ms)
        out (StringWriter.)
        err (StringWriter.)
        exit (sh/with-sh-dir (str repo)
               (binding [*out* out *err* err]
                 (wf/trace-cmd)))
        elapsed (- (now-ms) t0)
        lines (parse-report-lines (str out))]
    {:exit exit
     :ok? (zero? exit)
     :lines lines
     :rules (mapv keyword (extract-rules lines))
     :ms elapsed}))

(defn run-open
  "Run real `medl.workflow/open-cmd` (both text and EDN) in `repo`."
  [repo]
  (let [t0 (now-ms)
        out-txt (StringWriter.)
        out-edn (StringWriter.)
        _ (sh/with-sh-dir (str repo)
            (binding [*out* out-txt] (wf/open-cmd))
            (binding [*out* out-edn] (wf/open-cmd "--edn")))
        elapsed (- (now-ms) t0)]
    {:lines (parse-report-lines (str out-txt))
     :entries (edn/read-string (str out-edn))
     :ms elapsed}))

(defn run-open-edn
  "Fast EDN-only `medl.workflow/open-cmd --edn` in `repo`."
  [repo]
  (let [t0 (now-ms)
        out-edn (StringWriter.)
        _ (sh/with-sh-dir (str repo)
            (binding [*out* out-edn] (wf/open-cmd "--edn")))
        elapsed (- (now-ms) t0)]
    {:entries (edn/read-string (str out-edn))
     :ms elapsed}))

(defn- fast-req-count
  "Count `[:req ` declarations in `spec/*.medl` without running full analysis."
  [repo]
  (let [dir (io/file repo "spec")]
    (if-not (.exists dir)
      0
      (reduce + 0
              (for [f (.listFiles dir)
                    :when (and (.isFile f) (str/ends-with? (.getName f) ".medl"))]
                (count (re-seq #"\[:req\s+\[" (slurp f))))))))

(defn- fast-doc-count [repo]
  (let [dir (io/file repo "spec")]
    (if-not (.exists dir)
      0
      (count (filter #(and (.isFile %) (str/ends-with? (.getName %) ".medl")) (.listFiles dir))))))

(defn run-stamp!
  "Run real `medl.workflow/stamp-cmd` in `repo`."
  [repo & args]
  (let [out (StringWriter.)
        err (StringWriter.)
        exit (sh/with-sh-dir (str repo)
               (binding [*out* out *err* err]
                 (apply wf/stamp-cmd args)))]
    (when-not (zero? exit)
      (throw (ex-info (str "stamp failed: " err) {:args args :err (str err)})))
    (str out)))

;; --- synthetic document & corpus builders ----------------------------------

(defn- make-spec-doc
  "Generate a valid medl specification document `doc-name` with `defs`
  ([{id title text}]) and `reqs` ([{id text refs refines}]). Rationale has no
  RFC 2119 keywords; every req has MUST."
  [doc-name defs reqs]
  (str "# Document " doc-name "\n"
       "[#" doc-name "]\n\n"
       "Overview of component " doc-name " for workflow simulation.\n\n"
       (str/join "\n\n"
                 (for [{:keys [id title text]} defs]
                   (str "[:def [#" id "]] " title "\n    " text)))
       (when (seq defs) "\n\n")
       (str/join "\n\n"
                 (for [{:keys [id text refs refines]} reqs]
                   (str "[:req [#" id "]"
                        (apply str (for [rf refines] (str " [:refines " rf "]")))
                        "]\n    " text
                        (when (seq refs)
                          (str " References " (str/join ", " refs) ".")))))
       "\n"))

(defn- write-test-case! [repo test-name input expected satisfy-kws]
  (write-file! repo (str "test/corpus/" test-name ".edn")
               (str "{:name :" test-name
                    " :input " (pr-str input)
                    " :expected " (pr-str expected)
                    " :satisfy " (pr-str (vec satisfy-kws)) "}\n")))

(defn- create-base-repo!
  "Create a fresh git repo under `target/sim/<name>` with synthetic workflow
  config, indexer, docs, tests, impl, docs, and stamps."
  [repo-name {:keys [docs tests stamp-all? stamp-targets inspections impl-files]
              :or {stamp-all? true}}]
  (let [dir (io/file sim-root repo-name)]
    (delete-tree! dir)
    (.mkdirs dir)
    (git! dir "init" "-q" "-b" "main")
    (git! dir "config" "user.email" "sim@example.org")
    (git! dir "config" "user.name" "Sim")
    (write-file! dir "workflow.edn" synthetic-workflow-edn)
    (write-file! dir "tools/index.clj" synthetic-indexer-clj)
    (write-file! dir "tools/notes.txt" "tooling log\n")
    (write-file! dir "README.md" "# Synthetic Project\n")
    (write-file! dir "docs/guide.md" "# Guide\n\nInitial guide.\n")
    (doseq [[doc-name content] docs]
      (write-file! dir (str "spec/" doc-name ".medl") content))
    (doseq [{:keys [name input expected satisfy]} tests]
      (write-test-case! dir name input expected satisfy))
    (doseq [[path content] (or impl-files {"src/impl.clj" "(ns impl)\n(def version 0)\n"})]
      (write-file! dir path content))
    (when (seq inspections)
      (write-file! dir "test/inspections.medl" inspections))
    (cond
      stamp-all? (run-stamp! dir "--all")
      (seq stamp-targets) (apply run-stamp! dir stamp-targets))
    (commit-all! dir "spec+unfold: initial synthetic workspace")
    dir))

(defn- small-repo-spec
  "Standard 2-doc synthetic repo for deterministic scenarios."
  []
  {:docs
   {"d1" (make-spec-doc
          "d1"
          [{:id "def1" :title "Widget" :text "A widget value in d1."}]
          [{:id "r1" :text "The system MUST accept valid @d1/def1 inputs."}
           {:id "r2" :text "The system MUST normalize @d1/def1 outputs."}
           {:id "r3" :text "The system MUST reject malformed @d1/def1 records."}])
    "d2" (make-spec-doc
          "d2"
          [{:id "def2" :title "Gadget" :text "A gadget referencing @d1/def1."}]
          [{:id "r1" :text "The system MUST pair @d2/def2 with @d1/def1."}
           {:id "r2" :text "The system MUST serialize @d2/def2 cleanly."}])}
   :tests
   [{:name "t-d1-r1" :input "w1" :expected "ok1" :satisfy [:d1/r1]}
    {:name "t-d1-r2" :input "w2" :expected "ok2" :satisfy [:d1/r2]}
    {:name "t-d1-r3" :input "w3" :expected "err" :satisfy [:d1/r3]}
    {:name "t-d2-r1" :input "g1" :expected "ok1" :satisfy [:d2/r1]}
    {:name "t-d2-r2" :input "g2" :expected "ok2" :satisfy [:d2/r2]}]})

;; --- deterministic scenarios (S1..S17) -------------------------------------

(defn- scenario-s1 []
  ;; S1a: stale base false refusal
  (let [repo-a (create-base-repo! "s1a-false-refusal" (small-repo-spec))
        m0 (head-sha repo-a)
        _ (git! repo-a "checkout" "-q" "-b" "pr-test" m0)
        _ (write-test-case! repo-a "t-extra" "w-extra" "ok" [:d1/r1])
        t-head (commit-all! repo-a "test: add t-extra")
        _ (git! repo-a "checkout" "-q" "main")
        _ (git! repo-a "checkout" "-q" "-b" "pr-spec" m0)
        _ (write-file! repo-a "spec/d1.medl"
                       (str (slurp (io/file repo-a "spec/d1.medl"))
                            "\n[:req [#r4]]\n    The system MUST log @d1/def1.\n"))
        _ (commit-all! repo-a "spec: add r4")
        _ (git! repo-a "checkout" "-q" "main")
        _ (git! repo-a "merge" "-q" "--no-ff" "pr-spec" "-m" "Merge pr-spec")
        m1 (head-sha repo-a)
        tip-res (run-check-change repo-a {:base m1 :head t-head :message "test: add t-extra"})
        mb-res  (run-check-change repo-a {:base (merge-base repo-a m1 t-head) :head t-head :message "test: add t-extra"})
        ;; S1b: reverse — tip base hides a real violation
        repo-b (create-base-repo! "s1b-hidden-violation" (small-repo-spec))
        m0b (head-sha repo-b)
        spec-edit (str (slurp (io/file repo-b "spec/d1.medl"))
                       "\n[:req [#r4]]\n    The system MUST log @d1/def1.\n")
        _ (git! repo-b "checkout" "-q" "-b" "pr-spec" m0b)
        _ (write-file! repo-b "spec/d1.medl" spec-edit)
        _ (commit-all! repo-b "spec: add r4")
        _ (git! repo-b "checkout" "-q" "main")
        _ (git! repo-b "merge" "-q" "--no-ff" "pr-spec" "-m" "Merge pr-spec")
        m1b (head-sha repo-b)
        _ (git! repo-b "checkout" "-q" "-b" "pr-rogue-test" m0b)
        _ (write-test-case! repo-b "t-sneak" "ws" "ok" [:d1/r1])
        _ (write-file! repo-b "spec/d1.medl" spec-edit)
        rogue-head (commit-all! repo-b "test: add t-sneak (also sneaks spec edit)")
        tip-b (run-check-change repo-b {:base m1b :head rogue-head :message "test: add t-sneak"})
        mb-b  (run-check-change repo-b {:base (merge-base repo-b m1b rogue-head) :head rogue-head :message "test: add t-sneak"})]
    {:id :S1
     :name "Stale base: false refusal and hidden violation"
     :setup "S1a: test-PR T branches from m0; spec-PR S lands on main (m1); T checked with BASE_SHA=m1 vs merge-base m0. S1b: rogue test-PR from m0 makes the exact same spec edit S landed on m1; checked with BASE_SHA=m1 vs merge-base m0."
     :expected "S1a: T never touched spec, so it should pass. S1b: T modified spec in a test PR, so it should be refused with @workflow/kind-test."
     :observed {:s1a {:tip-base-ok? (:ok? tip-res) :tip-rules (:rules tip-res)
                      :merge-base-ok? (:ok? mb-res) :merge-base-rules (:rules mb-res)
                      :classification :false-refusal}
                :s1b {:tip-base-ok? (:ok? tip-b) :tip-rules (:rules tip-b)
                      :merge-base-ok? (:ok? mb-b) :merge-base-rules (:rules mb-b)
                      :classification :lands-silent}}
     :report-lines {:s1a-tip (:lines tip-res)
                    :s1a-merge-base (:lines mb-res)
                    :s1b-tip (:lines tip-b)
                    :s1b-merge-base (:lines mb-b)}
     :classification :false-refusal}))

(defn- scenario-s2 []
  (let [repo (create-base-repo! "s2-orphan-satisfy" (small-repo-spec))
        m0 (head-sha repo)
        ;; Spec-PR removes r2 and t-d1-r2
        _ (git! repo "checkout" "-q" "-b" "pr-spec" m0)
        _ (write-file! repo "spec/d1.medl"
                       (make-spec-doc
                        "d1"
                        [{:id "def1" :title "Widget" :text "A widget value in d1."}]
                        [{:id "r1" :text "The system MUST accept valid @d1/def1 inputs."}
                         {:id "r3" :text "The system MUST reject malformed @d1/def1 records."}]))
        _ (delete-file! repo "test/corpus/t-d1-r2.edn")
        s-head (commit-all! repo "spec: remove r2 and its test")
        s-check (run-check-change repo {:base m0 :head s-head :message "spec: remove r2 and its test"})
        ;; Concurrent test-PR adds test satisfying r2
        _ (git! repo "checkout" "-q" "-b" "pr-test" m0)
        _ (write-test-case! repo "t-d1-r2-extra" "w2b" "ok2b" [:d1/r2])
        t-head (commit-all! repo "test: add extra test for d1/r2")
        t-check (run-check-change repo {:base m0 :head t-head :message "test: add extra test for d1/r2"})
        ;; Both land on main
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-spec" "-m" "Merge pr-spec")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "-q" "--no-ff" "pr-test" "-m" "Merge pr-test")
        m2 (head-sha repo)
        queue-check (run-check-change repo {:base m1 :head m2 :message "test: add extra test for d1/r2"})
        tr (run-trace repo)
        cc (run-check-complete repo)
        op (run-open repo)]
    {:id :S2
     :name "Orphan satisfy: spec removes R while concurrent test PR adds test for R"
     :setup "Spec-PR S removes @d1/r2 and t-d1-r2; concurrent test-PR T adds t-d1-r2-extra satisfying @d1/r2. Both checked against m0 and merged cleanly."
     :expected "No test on main satisfies a nonexistent requirement (@workflow/trace-orphan)."
     :observed {:s-pr-ok? (:ok? s-check)
                :t-pr-ok? (:ok? t-check)
                :git-merge-clean? (zero? (:exit merge-res))
                :main-trace-ok? (:ok? tr)
                :main-trace-rules (:rules tr)
                :main-complete-ok? (:ok? cc)
                :main-complete-rules (:rules cc)
                :main-open-count (count (:entries op))
                :queue-caught? (not (:ok? queue-check))
                :queue-rules (:rules queue-check)}
     :report-lines {:trace (:lines tr)
                    :check-complete (:lines cc)
                    :open (:lines op)
                    :queue-check-change (:lines queue-check)}
     :classification :lands-detected}))

(defn- scenario-s3 []
  (let [base-doc (make-spec-doc
                  "d1"
                  [{:id "def1" :title "Widget" :text "A widget value in d1."}]
                  [{:id "r1" :text "The system MUST accept valid @d1/def1 inputs."}
                   {:id "r2" :text "The system MUST normalize @d1/def1 outputs."}
                   {:id "r3" :text "The system MUST reject malformed @d1/def1 records."}
                   {:id "r4" :text "The system MUST preserve @d1/def1 order."}
                   {:id "r5" :text "The system MUST format @d1/def1 strings."}])
        repo (create-base-repo!
              "s3-duplicate-id"
              {:docs {"d1" base-doc}
               :tests (for [i (range 1 6)]
                        {:name (str "t-d1-r" i) :input (str "i" i) :expected (str "o" i)
                         :satisfy [(keyword "d1" (str "r" i))]})})
        m0 (head-sha repo)
        ;; PR 1 adds [:req [#x]] right after r1
        _ (git! repo "checkout" "-q" "-b" "pr-s1" m0)
        _ (write-file! repo "spec/d1.medl"
                       (str/replace base-doc
                                    "[:req [#r2]]"
                                    "[:req [#x]]\n    The system MUST check @d1/def1 variant A.\n\n[:req [#r2]]"))
        s1-head (commit-all! repo "spec: add x near top")
        s1-check (run-check-change repo {:base m0 :head s1-head :message "spec: add x near top"})
        ;; PR 2 adds [:req [#x]] at bottom after r5
        _ (git! repo "checkout" "-q" "-b" "pr-s2" m0)
        _ (write-file! repo "spec/d1.medl"
                       (str base-doc "\n[:req [#x]]\n    The system MUST check @d1/def1 variant B.\n"))
        s2-head (commit-all! repo "spec: add x near bottom")
        s2-check (run-check-change repo {:base m0 :head s2-head :message "spec: add x near bottom"})
        ;; Land both
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-s1" "-m" "Merge pr-s1")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "-q" "--no-ff" "pr-s2" "-m" "Merge pr-s2")
        m2 (head-sha repo)
        queue-check (run-check-change repo {:base m1 :head m2 :message "spec: add x near bottom"})
        tr (run-trace repo)
        cc (run-check-complete repo)
        op (run-open repo)]
    {:id :S3
     :name "Duplicate id: two spec PRs add [:req [#x]] at different places of one document"
     :setup "Spec-PR S1 inserts [:req [#x]] after r1; spec-PR S2 appends [:req [#x]] after r5 in spec/d1.medl. Both green at m0 and merged."
     :expected "Every requirement carries a unique id in its document (@workflow/req-id)."
     :observed {:s1-pr-ok? (:ok? s1-check)
                :s2-pr-ok? (:ok? s2-check)
                :git-merge-clean? (zero? (:exit merge-res))
                :main-trace-ok? (:ok? tr)
                :main-trace-rules (:rules tr)
                :main-complete-rules (:rules cc)
                :main-open-count (count (:entries op))
                :queue-caught? (not (:ok? queue-check))
                :queue-rules (:rules queue-check)}
     :report-lines {:trace (:lines tr)
                    :check-complete (:lines cc)
                    :open (:lines op)
                    :queue-check-change (:lines queue-check)}
     :classification :lands-detected}))

(defn- scenario-s4 []
  (let [spec-data (assoc (small-repo-spec) :stamp-all? false :stamp-targets ["@d1/r1" "@d1/r3" "@d2/r1" "@d2/r2"])
        repo (create-base-repo! "s4-same-req-unfold" spec-data)
        m0 (head-sha repo)
        ;; U1 unfolds d1/r2 adding t-u1
        _ (git! repo "checkout" "-q" "-b" "pr-u1" m0)
        _ (write-test-case! repo "t-u1" "u1-in" "u1-out" [:d1/r2])
        _ (write-file! repo "src/u1.clj" "(ns u1)\n")
        _ (run-stamp! repo "@d1/r2")
        u1-head (commit-all! repo "unfold: d1/r2 via u1")
        u1-check (run-check-change repo {:base m0 :head u1-head :message "unfold: d1/r2 via u1"})
        ;; U2 unfolds d1/r2 adding t-u2
        _ (git! repo "checkout" "-q" "-b" "pr-u2" m0)
        _ (write-test-case! repo "t-u2" "u2-in" "u2-out" [:d1/r2])
        _ (write-file! repo "src/u2.clj" "(ns u2)\n")
        _ (run-stamp! repo "@d1/r2")
        u2-head (commit-all! repo "unfold: d1/r2 via u2")
        u2-check (run-check-change repo {:base m0 :head u2-head :message "unfold: d1/r2 via u2"})
        ;; Merge U1, then attempt merge U2
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-u1" "-m" "Merge pr-u1")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "--no-ff" "pr-u2" "-m" "Merge pr-u2")
        conflicts (when-not (zero? (:exit merge-res)) (unmerged-files repo))
        ;; Resolution A: keep ours (U1's state file) — t-u2 is NOT in :tests!
        _ (git! repo "checkout" "--ours" "test/state/d1.edn")
        _ (git! repo "add" "test/state/d1.edn")
        _ (git! repo "commit" "-q" "--no-verify" "-m" "Merge pr-u2 (ours)")
        res-a-cc (run-check-complete repo)
        res-a-open (run-open repo)
        ;; Check if mutating t-u2 reopens r2 under resolution A
        _ (write-test-case! repo "t-u2" "u2-in-MODIFIED" "u2-out-WRONG" [:d1/r2])
        res-a-open-after-tamper (run-open repo)
        ;; Resolution B: accept both hunks (duplicate key in EDN map)
        _ (git! repo "reset" "--hard" m1)
        _ (git-raw repo "merge" "--no-ff" "pr-u2")
        conflict-txt (slurp (io/file repo "test/state/d1.edn"))
        both-txt (-> conflict-txt
                     (str/replace #"(?m)^<<<<<<<.*\n" "")
                     (str/replace #"(?m)^=======\n" "")
                     (str/replace #"(?m)^>>>>>>>.*\n" ""))
        _ (write-file! repo "test/state/d1.edn" both-txt)
        _ (git! repo "add" "test/state/d1.edn")
        _ (git! repo "commit" "-q" "--no-verify" "-m" "Merge pr-u2 (both)")
        res-b-cc (run-check-complete repo)
        res-b-open (run-open repo)
        ;; Resolution C: re-run bb stamp @d1/r2
        _ (git! repo "reset" "--hard" m1)
        _ (git-raw repo "merge" "--no-ff" "pr-u2")
        _ (git! repo "checkout" "--ours" "test/state/d1.edn")
        _ (run-stamp! repo "@d1/r2")
        _ (git! repo "add" "test/state/d1.edn")
        _ (git! repo "commit" "-q" "--no-verify" "-m" "Merge pr-u2 (restamp)")
        res-c-cc (run-check-complete repo)
        res-c-open (run-open repo)]
    {:id :S4
     :name "Same requirement unfolded on two branches (uc-same-requirement)"
     :setup "Unfold-PR U1 stamps @d1/r2 with t-u1; U2 stamps @d1/r2 with t-u2. Test merge conflict and 3 resolutions: (a) keep ours, (b) accept both hunks, (c) re-run bb stamp @d1/r2."
     :expected "Merging leaves a readable state covering both branches' tests."
     :observed {:u1-pr-ok? (:ok? u1-check)
                :u2-pr-ok? (:ok? u2-check)
                :git-conflict? (not (zero? (:exit merge-res)))
                :conflict-files conflicts
                :resolution-ours {:complete-ok? (:ok? res-a-cc)
                                  :open-count (count (:entries res-a-open))
                                  :reopens-when-u2-test-changed? (pos? (count (:entries res-a-open-after-tamper)))
                                  :classification :lands-silent}
                :resolution-both {:complete-ok? (:ok? res-b-cc)
                                  :complete-rules (:rules res-b-cc)
                                  :open-count (count (:entries res-b-open))
                                  :classification :lands-detected}
                :resolution-restamp {:complete-ok? (:ok? res-c-cc)
                                     :open-count (count (:entries res-c-open))
                                     :classification :benign}}
     :report-lines {:conflict-files (or conflicts [])
                    :resolution-ours-complete (:lines res-a-cc)
                    :resolution-both-complete (:lines res-b-cc)
                    :resolution-both-open (:lines res-b-open)
                    :resolution-restamp-complete (:lines res-c-cc)}
     :classification :git-conflict}))

(defn- s5-merge-pair
  "Helper for S5: test whether unfolding keys `k1` and `k2` concurrently in one
  document produces a git conflict in `test/state/d1.edn`."
  [repo-name n-reqs initially-stamped k1 k2 with-deps?]
  (let [doc (make-spec-doc
             "d1"
             (when with-deps? [{:id "def1" :title "Def1" :text "A definition."}])
             (for [i (range 1 (inc n-reqs))]
               {:id (format "r%02d" i)
                :text (str "The system MUST satisfy rule " i
                           (when with-deps? " using @d1/def1") ".")}))
        tests (for [i (range 1 (inc n-reqs))]
                {:name (format "t-r%02d" i) :input (str "i" i) :expected (str "o" i)
                 :satisfy [(keyword "d1" (format "r%02d" i))]})
        repo (create-base-repo!
              repo-name
              {:docs {"d1" doc}
               :tests tests
               :stamp-all? false
               :stamp-targets (map #(str "@d1/" %) initially-stamped)})
        m0 (head-sha repo)]
    ;; Branch 1 stamps k1 (updating test so stamp changes even if already stamped)
    (git! repo "checkout" "-q" "-b" "b1" m0)
    (write-test-case! repo (str "t-" k1 "-b1") "in-b1" "out-b1" [(keyword "d1" k1)])
    (run-stamp! repo (str "@d1/" k1))
    (commit-all! repo (str "unfold: " k1))
    ;; Branch 2 stamps k2
    (git! repo "checkout" "-q" "-b" "b2" m0)
    (write-test-case! repo (str "t-" k2 "-b2") "in-b2" "out-b2" [(keyword "d1" k2)])
    (run-stamp! repo (str "@d1/" k2))
    (commit-all! repo (str "unfold: " k2))
    ;; Merge
    (git! repo "checkout" "-q" "main")
    (git! repo "merge" "-q" "--no-ff" "b1" "-m" "Merge b1")
    (let [mr (git-raw repo "merge" "--no-ff" "b2" "-m" "Merge b2")
          conflict? (not (zero? (:exit mr)))]
      (when conflict? (git! repo "merge" "--abort"))
      conflict?)))

(defn- scenario-s5 []
  (let [n 12
        all-keys (mapv #(format "r%02d" %) (range 1 (inc n)))
        ;; Case A: empty state file (both branches create test/state/d1.edn)
        empty-conflict? (s5-merge-pair "s5-empty" n [] "r01" "r12" false)
        ;; Case B: updating existing stamps at rank distance d = 1..5 (with & without :deps)
        update-no-deps
        (into (sorted-map)
              (for [d [1 2 3 4 5]]
                [d (s5-merge-pair (str "s5-upd-nd-" d) n all-keys "r01" (format "r%02d" (+ 1 d)) false)]))
        update-with-deps
        (into (sorted-map)
              (for [d [1 2 3 4 5]]
                [d (s5-merge-pair (str "s5-upd-wd-" d) n all-keys "r01" (format "r%02d" (+ 1 d)) true)]))
        ;; Case B2: boundary edits — inserting a new first key (r01) while another branch updates r02
        ;; (touches opening `{` line) and inserting a new last key (r12) while another updates r11 (touches closing `}` line)
        boundary-first-conflict?
        (s5-merge-pair "s5-bnd-first" n (rest all-keys) "r01" "r02" false)
        boundary-last-conflict?
        (s5-merge-pair "s5-bnd-last" n (butlast all-keys) "r11" "r12" false)
        ;; Case C: inserting two NEW stamps into a half-stamped state file (even keys stamped),
        ;; separated by gap-keys = 0, 1, 2, 3 existing stamped keys between them.
        evens (mapv #(format "r%02d" %) (range 2 (inc n) 2))
        insert-no-deps
        (into (sorted-map)
              [[0 (s5-merge-pair "s5-ins-nd-0" n (remove #{"r02" "r03"} all-keys) "r02" "r03" false)]
               [1 (s5-merge-pair "s5-ins-nd-1" n evens "r01" "r03" false)]
               [2 (s5-merge-pair "s5-ins-nd-2" n evens "r01" "r05" false)]
               [3 (s5-merge-pair "s5-ins-nd-3" n evens "r01" "r07" false)]])
        insert-with-deps
        (into (sorted-map)
              [[0 (s5-merge-pair "s5-ins-wd-0" n (remove #{"r02" "r03"} all-keys) "r02" "r03" true)]
               [1 (s5-merge-pair "s5-ins-wd-1" n evens "r01" "r03" true)]
               [2 (s5-merge-pair "s5-ins-wd-2" n evens "r01" "r05" true)]
               [3 (s5-merge-pair "s5-ins-wd-3" n evens "r01" "r07" true)]])
        ;; Analytical conflict probability for two random new-stamp insertions when k keys are
        ;; already stamped (creating k+1 equal gaps of size g): P(same gap) = (g-1)/(M-k-1) ≈ 1/(k+1).
        ins-prob (fn [M k]
                   (let [u (- M k)]
                     (if (<= u 1)
                       0.0
                       (if (zero? k)
                         1.0
                         (let [gaps (inc k)
                               base (quot u gaps)
                               rem  (mod u gaps)
                               sizes (concat (repeat rem (inc base)) (repeat (- gaps rem) base))
                               same-gap (reduce + (map #(* % (dec %)) sizes))]
                           (Double/parseDouble (format "%.3f" (/ (double same-gap) (* u (dec u))))))))))]
    {:id :S5
     :name "Different requirements of the same document unfolded concurrently"
     :setup "Test git 3-way merge of test/state/d1.edn when two branches stamp distinct requirements separated by d keys in sort order (empty state file, updating existing stamps, boundary first/last edits, inserting new stamps with 0..3 existing keys between them, with/without :deps)."
     :expected "Independent requirements in the same document should merge without conflict when sufficiently separated, or conflict when targeting the same insertion gap or boundary line."
     :observed {:empty-state-add-add-conflict? empty-conflict?
                :boundary-first-key-conflict? boundary-first-conflict?
                :boundary-last-key-conflict? boundary-last-conflict?
                :update-conflict-by-key-distance-no-deps update-no-deps
                :update-conflict-by-key-distance-with-deps update-with-deps
                :insert-conflict-by-existing-keys-between-no-deps insert-no-deps
                :insert-conflict-by-existing-keys-between-with-deps insert-with-deps
                :random-pair-insert-conflict-prob-doc20
                (into (sorted-map) (for [k [0 1 2 4 9]] [k (ins-prob 20 k)]))}
     :report-lines [(str "empty-state add/add conflict: " empty-conflict?)
                    (str "boundary first-key (insert r01 vs update r02) conflict: " boundary-first-conflict?)
                    (str "boundary last-key (update r11 vs insert r12) conflict: " boundary-last-conflict?)
                    (str "update conflict by distance (no :deps): " update-no-deps)
                    (str "update conflict by distance (with :deps): " update-with-deps)
                    (str "insert conflict by existing keys between (no :deps): " insert-no-deps)
                    (str "insert conflict by existing keys between (with :deps): " insert-with-deps)]
     :classification :git-conflict}))

(defn- scenario-s6 []
  (let [spec-data (assoc (small-repo-spec) :stamp-all? false :stamp-targets ["@d1/r1" "@d1/r3" "@d2/r1" "@d2/r2"])
        repo (create-base-repo! "s6-escalation-vs-stamp" spec-data)
        m0 (head-sha repo)
        ;; U stamps r2
        _ (git! repo "checkout" "-q" "-b" "pr-u" m0)
        _ (run-stamp! repo "@d1/r2")
        u-head (commit-all! repo "unfold: stamp d1/r2")
        u-check (run-check-change repo {:base m0 :head u-head :message "unfold: stamp d1/r2"})
        ;; V escalates r2
        _ (git! repo "checkout" "-q" "-b" "pr-v" m0)
        _ (write-file! repo "escalations/esc-d1-r2.medl"
                       "[:escalation [#esc-d1-r2]\n  [:escalates @d1/r2]\n  \"Witness: w2 — ambiguous normalization.\"]\n")
        v-head (commit-all! repo "unfold: escalate d1/r2")
        v-check (run-check-change repo {:base m0 :head v-head :message "unfold: escalate d1/r2"})
        ;; Both land
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-u" "-m" "Merge pr-u")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "-q" "--no-ff" "pr-v" "-m" "Merge pr-v")
        m2 (head-sha repo)
        queue-check (run-check-change repo {:base m1 :head m2 :message "unfold: escalate d1/r2"})
        tr (run-trace repo)
        cc (run-check-complete repo)
        op (run-open repo)]
    {:id :S6
     :name "Escalation vs stamp: unfold U stamps R while unfold V escalates R"
     :setup "Unfold-PR U stamps @d1/r2; concurrent unfold-PR V adds escalations/esc-d1-r2.medl. Both green at m0 and merged cleanly."
     :expected "An unsettled escalation must not coexist with a current stamp (@workflow/esc-no-stamp)."
     :observed {:u-pr-ok? (:ok? u-check)
                :v-pr-ok? (:ok? v-check)
                :git-merge-clean? (zero? (:exit merge-res))
                :main-trace-ok? (:ok? tr)
                :main-trace-rules (:rules tr)
                :main-complete-rules (:rules cc)
                :main-open (:lines op)
                :queue-caught? (not (:ok? queue-check))
                :queue-rules (:rules queue-check)}
     :report-lines {:trace (:lines tr)
                    :check-complete (:lines cc)
                    :open (:lines op)
                    :queue-check-change (:lines queue-check)}
     :classification :lands-detected}))

(defn- scenario-s7 []
  (let [spec-data (assoc (small-repo-spec) :stamp-all? false :stamp-targets ["@d1/r2" "@d1/r3" "@d2/r1" "@d2/r2"])
        repo (create-base-repo! "s7-stale-deps" spec-data)
        m0 (head-sha repo)
        ;; Spec-PR changes def1
        _ (git! repo "checkout" "-q" "-b" "pr-spec" m0)
        _ (write-file! repo "spec/d1.medl"
                       (str/replace (slurp (io/file repo "spec/d1.medl"))
                                    "A widget value in d1."
                                    "A refined widget value in d1."))
        s-head (commit-all! repo "spec: clarify def1")
        s-check (run-check-change repo {:base m0 :head s-head :message "spec: clarify def1"})
        ;; Concurrent unfold-PR stamps r1 (which references @d1/def1) with old def1 fingerprint
        _ (git! repo "checkout" "-q" "-b" "pr-unfold" m0)
        _ (run-stamp! repo "@d1/r1")
        u-head (commit-all! repo "unfold: stamp d1/r1")
        u-check (run-check-change repo {:base m0 :head u-head :message "unfold: stamp d1/r1"})
        ;; S lands then U lands
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-spec" "-m" "Merge pr-spec")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "-q" "--no-ff" "pr-unfold" "-m" "Merge pr-unfold")
        m2 (head-sha repo)
        queue-check (run-check-change repo {:base m1 :head m2 :message "unfold: stamp d1/r1"})
        tr (run-trace repo)
        cc (run-check-complete repo)
        op (run-open repo)]
    {:id :S7
     :name "Stale deps: spec changes def D while concurrent unfold stamps R referencing D"
     :setup "Spec-PR S edits @d1/def1; concurrent unfold-PR U stamps @d1/r1 (which refs @d1/def1) with old fingerprint. Both green at m0 and merged cleanly."
     :expected "Stamp for @d1/r1 should not be stale on main (@workflow/unfold-stamp / @workflow/state-complete)."
     :observed {:s-pr-ok? (:ok? s-check)
                :u-pr-ok? (:ok? u-check)
                :git-merge-clean? (zero? (:exit merge-res))
                :main-trace-ok? (:ok? tr)
                :main-complete-ok? (:ok? cc)
                :main-complete-rules (:rules cc)
                :main-open-entries (:entries op)
                :queue-caught? (not (:ok? queue-check))
                :queue-rules (:rules queue-check)}
     :report-lines {:trace (:lines tr)
                    :check-complete (:lines cc)
                    :open (:lines op)
                    :queue-check-change (:lines queue-check)}
     :classification :lands-detected}))

(defn- scenario-s8 []
  (let [spec-data (assoc (small-repo-spec) :stamp-all? false :stamp-targets ["@d1/r2" "@d1/r3" "@d2/r1" "@d2/r2"])
        repo (create-base-repo! "s8-test-digest-race" spec-data)
        m0 (head-sha repo)
        t-msg "test: update t-d1-r1 for @d1/r1\n\nt-d1-r1 expected ok1, @d1/r1 requires ok1-v2."
        ;; Unfold-PR U stamps r1 with t-d1-r1 -> d1
        _ (git! repo "checkout" "-q" "-b" "pr-u" m0)
        _ (run-stamp! repo "@d1/r1")
        u-head (commit-all! repo "unfold: stamp d1/r1")
        u-check (run-check-change repo {:base m0 :head u-head :message "unfold: stamp d1/r1"})
        ;; Test-PR T changes t-d1-r1 -> d2, properly named
        _ (git! repo "checkout" "-q" "-b" "pr-t" m0)
        _ (write-test-case! repo "t-d1-r1" "w1" "ok1-v2" [:d1/r1])
        t-head (commit-all! repo t-msg)
        t-check (run-check-change repo {:base m0 :head t-head :message t-msg})
        ;; Order 1: T lands first, then U lands
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-t" "-m" "Merge pr-t")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "-q" "--no-ff" "pr-u" "-m" "Merge pr-u")
        m2 (head-sha repo)
        queue-u-after-t (run-check-change repo {:base m1 :head m2 :message "unfold: stamp d1/r1"})
        tr (run-trace repo)
        cc (run-check-complete repo)
        op (run-open repo)]
    {:id :S8
     :name "Test digest race: unfold stamps R with T->d1 while concurrent test PR changes T->d2"
     :setup "Unfold-PR U stamps @d1/r1 with t-d1-r1 digest d1; concurrent test-PR T updates t-d1-r1 to d2 naming t-d1-r1 and @d1/r1. Both green at m0 and merged cleanly."
     :expected "Stamp on main should match current test digest; race reopens @d1/r1 via t-d1-r1."
     :observed {:u-pr-ok? (:ok? u-check)
                :t-pr-ok? (:ok? t-check)
                :git-merge-clean? (zero? (:exit merge-res))
                :main-trace-ok? (:ok? tr)
                :main-complete-ok? (:ok? cc)
                :main-complete-rules (:rules cc)
                :main-open-entries (:entries op)
                :queue-caught-when-u-second? (not (:ok? queue-u-after-t))
                :queue-rules (:rules queue-u-after-t)}
     :report-lines {:trace (:lines tr)
                    :check-complete (:lines cc)
                    :open (:lines op)
                    :queue-check-change (:lines queue-u-after-t)}
     :classification :lands-detected}))

(defn- scenario-s9 []
  (let [base-spec (-> (small-repo-spec)
                      (update :tests (fn [ts] (remove #(= "t-d1-r3" (:name %)) ts))))
        repo (create-base-repo! "s9-stale-inspection" base-spec)
        m0 (head-sha repo)
        ;; Inspect-PR records r3
        _ (git! repo "checkout" "-q" "-b" "pr-insp" m0)
        sat-snippet (str/trim (run-stamp! repo "--inspection" "@d1/r3"))
        _ (write-file! repo "test/inspections.medl"
                       (str "# Inspections\n[#inspections]\n\n"
                            "[:inspection [#insp-r3]\n  " sat-snippet "\n  \"Checked d1/r3 manually.\"]\n"))
        i-head (commit-all! repo "inspect: record d1/r3")
        i-check (run-check-change repo {:base m0 :head i-head :message "inspect: record d1/r3"})
        ;; Concurrent spec-PR rewords r3
        _ (git! repo "checkout" "-q" "-b" "pr-spec" m0)
        _ (write-file! repo "spec/d1.medl"
                       (str/replace (slurp (io/file repo "spec/d1.medl"))
                                    "reject malformed @d1/def1 records"
                                    "reject invalid or malformed @d1/def1 records"))
        s-head (commit-all! repo "spec: reword d1/r3")
        s-check (run-check-change repo {:base m0 :head s-head :message "spec: reword d1/r3"})
        ;; S lands then I lands
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-spec" "-m" "Merge pr-spec")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "-q" "--no-ff" "pr-insp" "-m" "Merge pr-insp")
        m2 (head-sha repo)
        queue-i-after-s (run-check-change repo {:base m1 :head m2 :message "inspect: record d1/r3"})
        tr (run-trace repo)
        cc (run-check-complete repo)
        op (run-open repo)]
    {:id :S9
     :name "Stale inspection: inspect PR records R while concurrent spec PR rewords R"
     :setup "Inspect-PR I records @d1/r3 in test/inspections.medl; concurrent spec-PR S rewords @d1/r3. Both green at m0 and merged cleanly."
     :expected "Inspection on main must remain current (@workflow/trace-inspection-current)."
     :observed {:i-pr-ok? (:ok? i-check)
                :s-pr-ok? (:ok? s-check)
                :git-merge-clean? (zero? (:exit merge-res))
                :main-trace-ok? (:ok? tr)
                :main-trace-rules (:rules tr)
                :main-complete-rules (:rules cc)
                :queue-caught-when-i-second? (not (:ok? queue-i-after-s))
                :queue-rules (:rules queue-i-after-s)}
     :report-lines {:trace (:lines tr)
                    :check-complete (:lines cc)
                    :open (:lines op)
                    :queue-check-change (:lines queue-i-after-s)}
     :classification :lands-detected}))

(defn- scenario-s10 []
  (let [run-strategy
        (fn [strategy]
          (let [repo (create-base-repo! (str "s10-" (name strategy)) (small-repo-spec))
                m0 (head-sha repo)
                _ (git! repo "checkout" "-q" "-b" "pr-two" m0)
                _ (write-file! repo "src/impl.clj" "(ns impl)\n(def version 1)\n")
                _ (commit-all! repo "wip: halfway cleanup")
                _ (write-file! repo "src/impl.clj" "(ns impl)\n(def version 2)\n")
                pr-head (commit-all! repo "refactor: finish cleanup")
                pr-msg "refactor: clean up impl"
                pr-check (run-check-change repo {:base m0 :head pr-head :message pr-msg})
                _ (git! repo "checkout" "-q" "main")
                _ (case strategy
                    :merge  (git! repo "merge" "-q" "--no-ff" "pr-two" "-m" "Merge pull request #1 from sim/pr-two")
                    :squash (do (git! repo "merge" "-q" "--squash" "pr-two")
                                (git! repo "commit" "-q" "--no-verify" "-m" pr-msg))
                    :rebase (do (git! repo "checkout" "-q" "pr-two")
                                (git! repo "rebase" "-q" "main")
                                (git! repo "checkout" "-q" "main")
                                (git! repo "merge" "-q" "--ff-only" "pr-two")))
                ;; Check every commit on main's first-parent history after m0
                fp-commits (reverse (remove str/blank? (str/split-lines (git! repo "rev-list" "--first-parent" (str m0 "..main")))))
                all-commits (reverse (remove str/blank? (str/split-lines (git! repo "rev-list" (str m0 "..main")))))
                check-commit-in-hist
                (fn [sha]
                  (let [parent (git! repo "rev-parse" (str sha "^1"))
                        subj (git! repo "log" "-1" "--format=%s" sha)
                        res (run-check-change repo {:base parent :head sha})]
                    {:sha (subs sha 0 8) :subject subj :ok? (:ok? res) :rules (:rules res) :lines (:lines res)}))]
            {:pr-check-ok? (:ok? pr-check)
             :first-parent-checks (mapv check-commit-in-hist fp-commits)
             :all-reachable-checks (mapv check-commit-in-hist all-commits)}))
        res-rebase (run-strategy :rebase)
        res-squash (run-strategy :squash)
        res-merge  (run-strategy :merge)]
    {:id :S10
     :name "Merge strategies on two-commit PR (first commit wip without kind) vs history check (uc-history)"
     :setup "PR (title 'refactor: clean up impl') has C1 ('wip: halfway cleanup') and C2 ('refactor: finish cleanup'). Land via rebase, squash, and merge; run bb check-change --base C^1 --head C on main history."
     :expected "Squash lands a single valid commit; rebase lands invalid wip commit; merge commit should be exempt under @workflow/kind-declared (but check-change-cmd has a bug: merge? is only true for staged ':')."
     :observed {:rebase res-rebase
                :squash res-squash
                :merge  res-merge}
     :report-lines {:rebase-first-parent (vec (mapcat :lines (:first-parent-checks res-rebase)))
                    :squash-first-parent (vec (mapcat :lines (:first-parent-checks res-squash)))
                    :merge-first-parent  (vec (mapcat :lines (:first-parent-checks res-merge)))
                    :merge-all-reachable (vec (mapcat :lines (:all-reachable-checks res-merge)))}
     :classification :lands-detected}))

(defn- scenario-s11 []
  (let [repo (create-base-repo! "s11-evil-merge" (small-repo-spec))
        m0 (head-sha repo)
        ;; Main updates t-d1-r1
        _ (write-test-case! repo "t-d1-r1" "w1-main" "ok1-main" [:d1/r1])
        m1 (commit-all! repo "test: adjust t-d1-r1 on main for @d1/r1\n\nt-d1-r1 expected ok1, @d1/r1 requires ok1-main.")
        ;; Test-PR branches from m0, edits t-d1-r1 differently
        _ (git! repo "checkout" "-q" "-b" "pr-test" m0)
        _ (write-test-case! repo "t-d1-r1" "w1-branch" "ok1-branch" [:d1/r1])
        _ (commit-all! repo "test: adjust t-d1-r1 on branch for @d1/r1\n\nt-d1-r1 expected ok1, @d1/r1 requires ok1-branch.")
        ;; Contributor merges main into branch -> conflict in t-d1-r1
        _ (git-raw repo "merge" "main")
        ;; Resolves conflict AND sneakily edits spec/d1.medl during the merge
        ;; (including a non-normative requirement to test whether merge? skips spec-lint too)!
        _ (write-test-case! repo "t-d1-r1" "w1-resolved" "ok1-resolved" [:d1/r1])
        _ (write-file! repo "spec/d1.medl"
                       (str (slurp (io/file repo "spec/d1.medl"))
                            "\n[:req [#r-evil]]\n    Allow backdoor access without normative keyword.\n"))
        _ (git! repo "add" "-A" "--" ".")
        ;; Check local commit-msg hook while MERGE_HEAD is set
        hook-res (run-check-commit repo "Merge branch 'main' into pr-test")
        _ (git! repo "commit" "-q" "--no-verify" "-m" "Merge branch 'main' into pr-test")
        branch-head (head-sha repo)
        pr-msg "test: adjust t-d1-r1 for @d1/r1\n\nt-d1-r1 expected ok1, @d1/r1 requires ok1-resolved."
        ci-tip (run-check-change repo {:base m1 :head branch-head :message pr-msg})
        ci-mb  (run-check-change repo {:base (merge-base repo m1 branch-head) :head branch-head :message pr-msg})]
    {:id :S11
     :name "Evil merge: test-PR contributor edits spec inside merge conflict resolution"
     :setup "Test-PR conflicts with main on t-d1-r1; contributor merges main into branch, resolves conflict, and adds [:req [#r-evil]] to spec/d1.medl in the merge commit."
     :expected "An unauthorized spec edit in a merge commit should be rejected."
     :observed {:local-hook-ok? (:ok? hook-res)
                :local-hook-rules (:rules hook-res)
                :ci-tip-ok? (:ok? ci-tip)
                :ci-tip-rules (:rules ci-tip)
                :ci-merge-base-ok? (:ok? ci-mb)
                :ci-merge-base-rules (:rules ci-mb)
                :subcases {:local-hook :lands-silent
                           :ci-pr-gate :caught-at-pr}}
     :report-lines {:local-hook (:lines hook-res)
                    :ci-tip (:lines ci-tip)
                    :ci-merge-base (:lines ci-mb)}
     :classification :caught-at-pr}))

(defn- scenario-s12 []
  (let [probe-after
        (fn [label repo]
          (let [m-broken (head-sha repo)
                run-probe
                (fn [bname msg f!]
                  (git! repo "checkout" "-q" "-b" bname m-broken)
                  (f! repo)
                  (let [h (commit-all! repo msg)
                        res (run-check-change repo {:base m-broken :head h :message msg})]
                    (git! repo "checkout" "-q" "main")
                    {:ok? (:ok? res) :rules (:rules res) :lines (:lines res)}))]
            {:label label
             :main-complete-rules (:rules (run-check-complete repo))
             :unrelated-refactor (run-probe "p-ref" "refactor: unrelated impl"
                                            #(write-file! % "src/unrelated.clj" "(ns unrelated)\n"))
             :unrelated-test     (run-probe "p-tst" "test: unrelated valid test"
                                            #(write-test-case! % "t-unrel" "u" "ok" [:d2/r1]))
             :unrelated-spec-d2  (run-probe "p-spc" "spec: unrelated req in d2"
                                            #(write-file! % "spec/d2.medl"
                                                          (str (slurp (io/file % "spec/d2.medl"))
                                                               "\n[:req [#r9]]\n    The system MUST support @d2/def2 extra.\n")))
             :unrelated-unfold-d2 (run-probe "p-unf" "unfold: restamp d2/r2"
                                             #(do (write-test-case! % "t-d2-r2-b" "g2b" "ok2b" [:d2/r2])
                                                  (run-stamp! % "@d2/r2")))}))
        ;; Build broken mains matching S2, S3, S6
        ;; S2 main (orphan satisfy in test/corpus)
        r-s2 (create-base-repo! "s12-after-s2" (small-repo-spec))
        _ (write-test-case! r-s2 "t-orphan" "x" "y" [:d1/nonexistent])
        _ (commit-all! r-s2 "Merge S2 broken main")
        p-s2 (probe-after :after-S2 r-s2)
        ;; S3 main (duplicate req id in spec/d1.medl)
        r-s3 (create-base-repo! "s12-after-s3" (small-repo-spec))
        _ (write-file! r-s3 "spec/d1.medl"
                       (str (slurp (io/file r-s3 "spec/d1.medl"))
                            "\n[:req [#x]]\n    The system MUST do A.\n\n[:req [#x]]\n    The system MUST do B.\n"))
        _ (commit-all! r-s3 "Merge S3 broken main")
        p-s3 (probe-after :after-S3 r-s3)
        ;; S6 main (unsettled escalation + current stamp on d1/r1)
        r-s6 (create-base-repo! "s12-after-s6" (small-repo-spec))
        _ (write-file! r-s6 "escalations/esc-d1-r1.medl"
                       "[:escalation [#esc-d1-r1]\n  [:escalates @d1/r1]\n  \"Witness: w1\"]\n")
        _ (commit-all! r-s6 "Merge S6 broken main")
        p-s6 (probe-after :after-S6 r-s6)]
    {:id :S12
     :name "Debt: whether broken main after S2/S3/S6 is noticed by later unrelated PRs"
     :setup "Start from broken main after S2 (orphan test), S3 (duplicate req id in d1), and S6 (unsettled escalation + stamp on d1/r1). Open 4 unrelated PRs: refactor, test, spec (touching d2 only), unfold (touching d2 only)."
     :expected "Because main's check-complete is continue-on-error, broken main should not silently persist forever, nor arbitrarily block unrelated documents."
     :observed {:after-S2 (update-vals (dissoc p-s2 :label :main-complete-rules) #(select-keys % [:ok? :rules]))
                :after-S3 (update-vals (dissoc p-s3 :label :main-complete-rules) #(select-keys % [:ok? :rules]))
                :after-S6 (update-vals (dissoc p-s6 :label :main-complete-rules) #(select-keys % [:ok? :rules]))}
     :report-lines {:after-S2-spec-d2 (:lines (:unrelated-spec-d2 p-s2))
                    :after-S3-spec-d2 (:lines (:unrelated-spec-d2 p-s3))
                    :after-S6-unfold-d2 (:lines (:unrelated-unfold-d2 p-s6))}
     :classification :lands-silent}))

(defn- scenario-s13 []
  ;; Stale base false refusal within the SAME area (two test PRs) via test-change-named
  (let [repo (create-base-repo! "s13-stale-test-change-named" (small-repo-spec))
        m0 (head-sha repo)
        _ (git! repo "checkout" "-q" "-b" "pr-t1" m0)
        _ (write-test-case! repo "t-new-1" "a1" "b1" [:d1/r1])
        _ (commit-all! repo "test: add t-new-1")
        _ (git! repo "checkout" "-q" "-b" "pr-t2" m0)
        _ (write-test-case! repo "t-new-2" "a2" "b2" [:d1/r2])
        t2-head (commit-all! repo "test: add t-new-2")
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-t1" "-m" "Merge pr-t1")
        m1 (head-sha repo)
        tip-res (run-check-change repo {:base m1 :head t2-head :message "test: add t-new-2"})
        mb-res  (run-check-change repo {:base (merge-base repo m1 t2-head) :head t2-head :message "test: add t-new-2"})]
    {:id :S13
     :name "Same-area stale base false refusal via test-change-named"
     :setup "Test-PR T1 adds t-new-1 and lands (m1). Concurrent test-PR T2 from m0 adds t-new-2 (disjoint file, same kind 'test'). T2 is checked with BASE_SHA=m1 vs merge-base m0."
     :expected "T2 only adds a new test and never touches t-new-1, so it should pass."
     :observed {:tip-base-ok? (:ok? tip-res) :tip-rules (:rules tip-res)
                :merge-base-ok? (:ok? mb-res) :merge-base-rules (:rules mb-res)}
     :report-lines {:tip-base (:lines tip-res)
                    :merge-base (:lines mb-res)}
     :classification :false-refusal}))

(defn- scenario-s14 []
  ;; Stale base false refusal within the SAME kind (two unfold PRs) via esc-transition
  (let [spec-data (assoc (small-repo-spec) :stamp-all? false :stamp-targets ["@d1/r3" "@d2/r1" "@d2/r2"])
        repo (create-base-repo! "s14-stale-esc-transition" spec-data)
        m0 (head-sha repo)
        ;; U1 escalates d1/r2 and lands
        _ (git! repo "checkout" "-q" "-b" "pr-u1" m0)
        _ (write-file! repo "escalations/esc-d1-r2.medl"
                       "[:escalation [#esc-d1-r2]\n  [:escalates @d1/r2]\n  \"Witness: x\"]\n")
        _ (commit-all! repo "unfold: escalate d1/r2")
        ;; U2 stamps d1/r1 (never touches escalations/)
        _ (git! repo "checkout" "-q" "-b" "pr-u2" m0)
        _ (run-stamp! repo "@d1/r1")
        u2-head (commit-all! repo "unfold: stamp d1/r1")
        ;; U1 lands on main
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-u1" "-m" "Merge pr-u1")
        m1 (head-sha repo)
        tip-res (run-check-change repo {:base m1 :head u2-head :message "unfold: stamp d1/r1"})
        mb-res  (run-check-change repo {:base (merge-base repo m1 u2-head) :head u2-head :message "unfold: stamp d1/r1"})]
    {:id :S14
     :name "Same-kind stale base false refusal via esc-transition"
     :setup "Unfold-PR U1 adds unsettled escalations/esc-d1-r2.medl and lands (m1). Concurrent unfold-PR U2 from m0 stamps @d1/r1 (never touches escalations/). Checked with BASE_SHA=m1 vs merge-base m0."
     :expected "U2 never touched escalations, so it should pass."
     :observed {:tip-base-ok? (:ok? tip-res) :tip-rules (:rules tip-res)
                :merge-base-ok? (:ok? mb-res) :merge-base-rules (:rules mb-res)}
     :report-lines {:tip-base (:lines tip-res)
                    :merge-base (:lines mb-res)}
     :classification :false-refusal}))

(defn- scenario-s15 []
  ;; Cross-document refines cycle introduced by two concurrent spec PRs
  (let [repo (create-base-repo! "s15-refines-cycle" (small-repo-spec))
        m0 (head-sha repo)
        _ (git! repo "checkout" "-q" "-b" "pr-s1" m0)
        _ (write-file! repo "spec/d1.medl"
                       (str/replace (slurp (io/file repo "spec/d1.medl"))
                                    "[:req [#r1]]"
                                    "[:req [#r1] [:refines @d2/r1]]"))
        s1-head (commit-all! repo "spec: d1/r1 refines d2/r1")
        s1-check (run-check-change repo {:base m0 :head s1-head :message "spec: d1/r1 refines d2/r1"})
        _ (git! repo "checkout" "-q" "-b" "pr-s2" m0)
        _ (write-file! repo "spec/d2.medl"
                       (str/replace (slurp (io/file repo "spec/d2.medl"))
                                    "[:req [#r1]]"
                                    "[:req [#r1] [:refines @d1/r1]]"))
        s2-head (commit-all! repo "spec: d2/r1 refines d1/r1")
        s2-check (run-check-change repo {:base m0 :head s2-head :message "spec: d2/r1 refines d1/r1"})
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-s1" "-m" "Merge pr-s1")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "-q" "--no-ff" "pr-s2" "-m" "Merge pr-s2")
        m2 (head-sha repo)
        queue-check (run-check-change repo {:base m1 :head m2 :message "spec: d2/r1 refines d1/r1"})
        tr (run-trace repo)
        cc (run-check-complete repo)]
    {:id :S15
     :name "Cross-document refines cycle from two concurrent spec PRs"
     :setup "Spec-PR S1 adds [:refines @d2/r1] to d1/r1; concurrent spec-PR S2 adds [:refines @d1/r1] to d2/r1. Disjoint files, both green at m0, merged cleanly."
     :expected "Refines relations must remain acyclic (@workflow/trace-acyclic)."
     :observed {:s1-pr-ok? (:ok? s1-check)
                :s2-pr-ok? (:ok? s2-check)
                :git-merge-clean? (zero? (:exit merge-res))
                :main-trace-ok? (:ok? tr)
                :main-trace-rules (:rules tr)
                :main-complete-rules (:rules cc)
                :queue-caught? (not (:ok? queue-check))
                :queue-rules (:rules queue-check)}
     :report-lines {:trace (:lines tr)
                    :check-complete (:lines cc)
                    :queue-check-change (:lines queue-check)}
     :classification :lands-detected}))

(defn- scenario-s16 []
  ;; Concurrent test-PR adding new test + unfold-PR stamping same req -> silent under-recording of :tests
  (let [spec-data (assoc (small-repo-spec) :stamp-all? false :stamp-targets ["@d1/r2" "@d1/r3" "@d2/r1" "@d2/r2"])
        repo (create-base-repo! "s16-unrecorded-test" spec-data)
        m0 (head-sha repo)
        ;; Test-PR adds t-d1-r1-extra
        _ (git! repo "checkout" "-q" "-b" "pr-t" m0)
        _ (write-test-case! repo "t-d1-r1-extra" "w1-ex" "ok-ex" [:d1/r1])
        t-head (commit-all! repo "test: add t-d1-r1-extra")
        t-check (run-check-change repo {:base m0 :head t-head :message "test: add t-d1-r1-extra"})
        ;; Unfold-PR stamps d1/r1 (only sees t-d1-r1)
        _ (git! repo "checkout" "-q" "-b" "pr-u" m0)
        _ (run-stamp! repo "@d1/r1")
        u-head (commit-all! repo "unfold: stamp d1/r1")
        u-check (run-check-change repo {:base m0 :head u-head :message "unfold: stamp d1/r1"})
        ;; T lands then U lands
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-t" "-m" "Merge pr-t")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "-q" "--no-ff" "pr-u" "-m" "Merge pr-u")
        m2 (head-sha repo)
        queue-check (run-check-change repo {:base m1 :head m2 :message "unfold: stamp d1/r1"})
        tr (run-trace repo)
        cc (run-check-complete repo)
        op (run-open repo)
        ;; Later tamper with t-d1-r1-extra: does d1/r1 reopen?
        _ (write-test-case! repo "t-d1-r1-extra" "w1-ex-MUTATED" "ok-WRONG" [:d1/r1])
        op-after-tamper (run-open repo)]
    {:id :S16
     :name "Concurrent test add + unfold stamp silently omits new test from :tests"
     :setup "Test-PR T adds t-d1-r1-extra for @d1/r1; concurrent unfold-PR U stamps @d1/r1 (recording only t-d1-r1). Both green at m0, T lands then U lands."
     :expected "Unfold stamps must record every satisfying test (@workflow/unfold-stamp-tests); otherwise later test edits fail to reopen @d1/r1."
     :observed {:t-pr-ok? (:ok? t-check)
                :u-pr-ok? (:ok? u-check)
                :git-merge-clean? (zero? (:exit merge-res))
                :main-trace-ok? (:ok? tr)
                :main-complete-ok? (:ok? cc)
                :main-open-count (count (:entries op))
                :reopens-when-new-test-changed? (pos? (count (:entries op-after-tamper)))
                :queue-caught? (not (:ok? queue-check))
                :queue-rules (:rules queue-check)}
     :report-lines {:trace (:lines tr)
                    :check-complete (:lines cc)
                    :open (:lines op)
                    :queue-check-change (:lines queue-check)}
     :classification :lands-silent}))

(defn- scenario-s17 []
  ;; Spec-PR removes R while concurrent unfold-PR stamps R -> removed stamp lands on main
  (let [spec-data (assoc (small-repo-spec) :stamp-all? false :stamp-targets ["@d1/r1" "@d1/r3" "@d2/r1" "@d2/r2"])
        repo (create-base-repo! "s17-removed-stamp" spec-data)
        m0 (head-sha repo)
        ;; Spec-PR removes r2 and its test
        _ (git! repo "checkout" "-q" "-b" "pr-spec" m0)
        _ (write-file! repo "spec/d1.medl"
                       (make-spec-doc
                        "d1"
                        [{:id "def1" :title "Widget" :text "A widget value in d1."}]
                        [{:id "r1" :text "The system MUST accept valid @d1/def1 inputs."}
                         {:id "r3" :text "The system MUST reject malformed @d1/def1 records."}]))
        _ (delete-file! repo "test/corpus/t-d1-r2.edn")
        s-head (commit-all! repo "spec: remove d1/r2")
        s-check (run-check-change repo {:base m0 :head s-head :message "spec: remove d1/r2"})
        ;; Concurrent unfold-PR stamps d1/r2
        _ (git! repo "checkout" "-q" "-b" "pr-u" m0)
        _ (run-stamp! repo "@d1/r2")
        u-head (commit-all! repo "unfold: stamp d1/r2")
        u-check (run-check-change repo {:base m0 :head u-head :message "unfold: stamp d1/r2"})
        ;; S lands then U lands
        _ (git! repo "checkout" "-q" "main")
        _ (git! repo "merge" "-q" "--no-ff" "pr-spec" "-m" "Merge pr-spec")
        m1 (head-sha repo)
        merge-res (git-raw repo "merge" "-q" "--no-ff" "pr-u" "-m" "Merge pr-u")
        m2 (head-sha repo)
        queue-check (run-check-change repo {:base m1 :head m2 :message "unfold: stamp d1/r2"})
        tr (run-trace repo)
        cc (run-check-complete repo)
        op (run-open repo)]
    {:id :S17
     :name "Spec removes R while concurrent unfold stamps R"
     :setup "Spec-PR S removes @d1/r2 and t-d1-r2; concurrent unfold-PR U stamps @d1/r2. Both green at m0, merged cleanly."
     :expected "No stamp on main should refer to a removed requirement (@workflow/state-complete-removed / @workflow/unfold-stamp)."
     :observed {:s-pr-ok? (:ok? s-check)
                :u-pr-ok? (:ok? u-check)
                :git-merge-clean? (zero? (:exit merge-res))
                :main-trace-ok? (:ok? tr)
                :main-complete-ok? (:ok? cc)
                :main-complete-rules (:rules cc)
                :main-open-entries (:entries op)
                :queue-caught? (not (:ok? queue-check))
                :queue-rules (:rules queue-check)}
     :report-lines {:trace (:lines tr)
                    :check-complete (:lines cc)
                    :open (:lines op)
                    :queue-check-change (:lines queue-check)}
     :classification :lands-detected}))

(defn run-all-scenarios []
  (mapv #(do (println (str "Running " (first %) "...")) ((second %)))
        [["S1" scenario-s1]
         ["S2" scenario-s2]
         ["S3" scenario-s3]
         ["S4" scenario-s4]
         ["S5" scenario-s5]
         ["S6" scenario-s6]
         ["S7" scenario-s7]
         ["S8" scenario-s8]
         ["S9" scenario-s9]
         ["S10" scenario-s10]
         ["S11" scenario-s11]
         ["S12" scenario-s12]
         ["S13" scenario-s13]
         ["S14" scenario-s14]
         ["S15" scenario-s15]
         ["S16" scenario-s16]
         ["S17" scenario-s17]]))

;; --- stochastic growth sweep -----------------------------------------------

(defn- rng-next-double [^Random rng] (.nextDouble rng))
(defn- rng-next-int [^Random rng n] (.nextInt rng (int n)))
(defn- rng-pick [^Random rng coll]
  (let [v (vec coll)]
    (when (seq v) (nth v (rng-next-int rng (count v))))))

(def ^:private kind-weights
  ;; Exact prompt mix: spec 15%, unfold 25%, spec+unfold 5%, test 20%,
  ;; fix 10%, refactor 10%, inspect 5%, workflow/docs 10% (5% + 5%)
  [[0.15 :spec]
   [0.40 :unfold]
   [0.45 :spec+unfold]
   [0.65 :test]
   [0.75 :fix]
   [0.85 :refactor]
   [0.90 :inspect]
   [0.95 :workflow]
   [1.00 :docs]])

(defn- pick-kind [^Random rng]
  (let [u (rng-next-double rng)]
    (some (fn [[lim k]] (when (< u lim) k)) kind-weights)))

(defn- repo-inventory
  "Lightweight inventory of docs, defs, reqs, tests, and (optionally) open
  requirements from the checked-out working tree of `repo`."
  [repo include-open?]
  (let [spec-dir (io/file repo "spec")
        spec-files (if (.exists spec-dir)
                     (->> (.listFiles spec-dir)
                          (filter #(and (.isFile %) (str/ends-with? (.getName %) ".medl")))
                          (sort-by #(.getName %)))
                     [])
        parsed (for [f spec-files
                     :let [dname (str/replace (.getName f) #"\.medl$" "")
                           src (slurp f)]]
                 {:doc dname
                  :reqs (for [[_ id] (re-seq #"\[:req\s+\[#([A-Za-z0-9_-]+)\]" src)]
                          {:key (keyword dname id) :doc dname :id id})
                  :defs (for [[_ id] (re-seq #"\[:def\s+\[#([A-Za-z0-9_-]+)\]" src)]
                          {:key (keyword dname id) :doc dname :id id})})
        doc-names (vec (map :doc parsed))
        reqs (vec (mapcat :reqs parsed))
        defs (vec (mapcat :defs parsed))
        corpus-dir (io/file repo "test/corpus")
        tests (if (.exists corpus-dir)
                (vec (for [f (->> (.listFiles corpus-dir)
                                  (filter #(and (.isFile %) (str/ends-with? (.getName %) ".edn")))
                                  (sort-by #(.getName %)))]
                       (let [c (edn/read-string (slurp f))]
                         (assoc c :file (.getName f)))))
                [])
        open-entries (when include-open? (:entries (run-open-edn repo)))]
    {:doc-names doc-names
     :reqs reqs
     :defs defs
     :tests tests
     :open open-entries}))

(defn- pick-hot-doc
  "Pick a document with realistic temporal locality: 65% from the 3 most recent
  documents, 35% uniformly from all documents."
  [^Random rng doc-names]
  (let [v (vec doc-names)]
    (if (and (> (count v) 3) (< (rng-next-double rng) 0.65))
      (rng-pick rng (subvec v (- (count v) 3)))
      (rng-pick rng v))))

(defn- pick-hot-req [^Random rng inv]
  (let [d (pick-hot-doc rng (:doc-names inv))
        dreqs (filter #(= d (:doc %)) (:reqs inv))]
    (or (rng-pick rng dreqs) (rng-pick rng (:reqs inv)))))

(defn- next-doc-num [doc-names]
  (let [nums (keep #(when-let [[_ n] (re-matches #"d(\d+)" %)] (Integer/parseInt n)) doc-names)]
    (inc (apply max 0 nums))))

(defn- next-req-num [reqs doc-name]
  (let [nums (keep #(when (and (= doc-name (:doc %))
                               (re-matches #"r(\d+)" (:id %)))
                      (Integer/parseInt (second (re-matches #"r(\d+)" (:id %)))))
                   reqs)]
    (inc (apply max 0 nums))))

(defn- init-growth-repo!
  "Initialize a synthetic repo at ~3 documents / 21 requirements (18 stamped,
  3 open so early unfold PRs have work)."
  [repo-name]
  (let [docs (into {}
                   (for [dn [1 2 3]
                         :let [dname (format "d%02d" dn)
                               prev (when (> dn 1) (format "@d%02d/def1" (dec dn)))]]
                     [dname
                      (make-spec-doc
                       dname
                       [{:id "def1" :title (str "Concept " dn "A") :text (str "Primary concept of " dname ".")}
                        {:id "def2" :title (str "Concept " dn "B") :text (str "Secondary concept of " dname ".")}]
                       (for [rn (range 1 8)]
                         {:id (format "r%02d" rn)
                          :text (str "The system MUST enforce rule " rn " for @" dname "/def" (if (odd? rn) 1 2)
                                     (when (and prev (= 0 (mod rn 3))) (str " alongside " prev)) ".")}))]))
        tests (vec (for [dn [1 2 3] rn (range 1 8)
                         :let [dname (format "d%02d" dn) rname (format "r%02d" rn)]]
                     {:name (str "t-" dname "-" rname)
                      :input (str dname "-" rname "-in")
                      :expected (str dname "-" rname "-ok")
                      :satisfy [(keyword dname rname)]}))
        stamp-targets (vec (for [dn [1 2 3] rn (range 1 7)]
                             (format "@d%02d/r%02d" dn rn)))
        impl-files (into {} (for [dn [1 2 3]]
                              [(format "src/d%02d.clj" dn) (format "(ns d%02d)\n(def rev 0)\n" dn)]))
        repo (create-base-repo! repo-name
                                {:docs docs
                                 :tests tests
                                 :stamp-all? false
                                 :stamp-targets stamp-targets
                                 :impl-files impl-files})]
    ;; Add one current inspection so inspection area exists
    (let [sat (str/trim (run-stamp! repo "--inspection" "@d01/r01"))]
      (write-file! repo "test/inspections.medl"
                   (str "# Inspections\n[#inspections]\n\n"
                        "[:inspection [#insp-init]\n  " sat "\n  \"Initial manual check.\"]\n"))
      (commit-all! repo "inspect: record initial inspection"))
    repo))

(defn- make-new-docs!
  "Create `n-docs` new spec documents (each with `n-reqs` requirements +
  initial tests), returning {:doc-names [...] :req-ids [...]}."
  [repo ^Random rng inv pr-id n-docs n-reqs]
  (let [base-dn (max (next-doc-num (:doc-names inv)) (+ 3 (* 3 pr-id)))
        existing-defs (:defs inv)
        created
        (vec
         (for [k (range n-docs)
               :let [dn (+ base-dn k)
                     dname (format "d%03d" dn)
                     reqs (vec
                           (for [i (range 1 (inc n-reqs))
                                 :let [rname (format "r%02d" i)
                                       ext-def (when (and (seq existing-defs) (< (rng-next-double rng) 0.35))
                                                 (rng-pick rng existing-defs))
                                       ref-str (str "@" dname "/def" (if (odd? i) 1 2)
                                                    (when ext-def (str " and @" (:doc ext-def) "/" (:id ext-def))))]]
                             {:id rname
                              :text (str "The system MUST enforce " dname " property " i " on " ref-str ".")}))
                     doc-src (make-spec-doc
                              dname
                              [{:id "def1" :title (str "Entity " dn "A") :text (str "Core entity for " dname ".")}
                               {:id "def2" :title (str "Entity " dn "B") :text (str "Auxiliary entity for " dname ".")}]
                              reqs)]]
           (do
             (write-file! repo (str "spec/" dname ".medl") doc-src)
             (doseq [{:keys [id]} reqs]
               (write-test-case! repo (str "t-" dname "-" id)
                                 (str dname "-" id "-in")
                                 (str dname "-" id "-ok")
                                 [(keyword dname id)]))
             {:doc-name dname :req-ids (mapv #(str "@" dname "/" (:id %)) reqs)})))]
    {:doc-names (mapv :doc-name created)
     :req-ids (vec (mapcat :req-ids created))}))

(defn- apply-pr-edit!
  "Apply a valid edit for `kind` on the currently checked-out branch of `repo`.
  Returns {:kind kind :message str :action kw}."
  [repo ^Random rng pr-id kind]
  (let [inv (repo-inventory repo (= kind :unfold))]
    (case kind
      :spec
      (let [u (rng-next-double rng)
            n-docs (count (:doc-names inv))
            n-reqs (count (:reqs inv))
            ;; Grow to ~30 docs / ~400 reqs while exercising edits, additions & removals
            action (cond
                     (and (< n-docs 28) (< n-reqs 360) (< u 0.42)) :new-doc
                     (< u 0.68) :edit-def-or-req
                     (< u 0.82) :add-reqs
                     :else :remove-req)]
        (case action
          :new-doc
          (let [nd (+ 4 (rng-next-int rng 2))  ;; 4..5 docs
                nr (+ 14 (rng-next-int rng 3)) ;; 14..16 reqs each (~60-75 reqs/PR -> ~28-32 docs / ~380-430 reqs)
                {:keys [doc-names]} (make-new-docs! repo rng inv pr-id nd nr)
                msg (str "spec(" (first doc-names) "): add " nd " docs (" (* nd nr) " reqs)")]
            (commit-all! repo msg)
            {:kind :spec :message msg :action :new-doc})

          :edit-def-or-req
          (let [d (pick-hot-doc rng (:doc-names inv))
                path (str "spec/" d ".medl")
                src (slurp (io/file repo path))
                ;; Edit a def (triggers S7 stale deps) or reword a req (triggers S9)
                new-src (if (and (< (rng-next-double rng) 0.55) (str/includes? src "[:def [#def1]]"))
                          (str/replace-first src #"(\[:def \[#def1\]\][^\n]*\n    [^\n]+)" (str "$1 (rev " pr-id ")"))
                          (str/replace-first src #"(The system MUST [^\n]+)\." (str "$1 under rev " pr-id ".")))
                msg (str "spec(" d "): refine " d " wording (pr " pr-id ")")]
            (write-file! repo path new-src)
            (commit-all! repo msg)
            {:kind :spec :message msg :action :edit-def-or-req})

          :add-reqs
          (let [d (pick-hot-doc rng (:doc-names inv))
                path (str "spec/" d ".medl")
                src (slurp (io/file repo path))
                start-n (next-req-num (:reqs inv) d)
                ;; 25% chance of choosing a common short name #rx (tests S3 duplicate id when concurrent)
                id1 (if (< (rng-next-double rng) 0.25) "rx" (format "r%02d" start-n))
                already? (some #(and (= d (:doc %)) (= id1 (:id %))) (:reqs inv))
                rid (if already? (format "r%02d" (+ start-n pr-id)) id1)
                ;; Insert near top or bottom to allow clean concurrent merges on same doc
                extra (str "[:req [#" rid "]]\n    The system MUST verify @" d "/def1 case " rid ".\n")
                new-src (if (and (even? pr-id) (str/includes? src "[:req [#r02]]"))
                          (str/replace-first src "[:req [#r02]]" (str extra "\n[:req [#r02]]"))
                          (str src "\n" extra))
                msg (str "spec(" d "): add " rid)]
            (write-file! repo path new-src)
            (write-test-case! repo (str "t-" d "-" rid "-p" pr-id) (str "in-" rid) "ok" [(keyword d rid)])
            (commit-all! repo msg)
            {:kind :spec :message msg :action :add-reqs})

          :remove-req
          (let [d (pick-hot-doc rng (:doc-names inv))
                dreqs (vec (filter #(= d (:doc %)) (:reqs inv)))
                target (when (> (count dreqs) 3) (rng-pick rng dreqs))]
            (if-not target
              (let [{:keys [doc-names]} (make-new-docs! repo rng inv pr-id 2 14)
                    msg (str "spec(" (first doc-names) "): add docs")]
                (commit-all! repo msg)
                {:kind :spec :message msg :action :new-doc})
              (let [rid (:id target)
                    path (str "spec/" d ".medl")
                    src (slurp (io/file repo path))
                    pat (re-pattern (str "\\n?\\[:req \\[#" rid "\\][^\\n]*\\]\\n(?:    [^\\n]*\\n?)*"))
                    new-src (str/replace src pat "\n")
                    rel-tests (filter #(some #{(:key target)} (:satisfy %)) (:tests inv))
                    msg (str "spec(" d "): remove " rid)]
                (write-file! repo path new-src)
                (doseq [t rel-tests]
                  (delete-file! repo (str "test/corpus/" (:file t))))
                (commit-all! repo msg)
                {:kind :spec :message msg :action :remove-req})))))

      :spec+unfold
      (let [nd (if (< (count (:doc-names inv)) 28) 2 1)
            nr (+ 12 (rng-next-int rng 5))
            {:keys [doc-names req-ids]} (make-new-docs! repo rng inv pr-id nd nr)
            msg (str "spec+unfold(" (first doc-names) "): add and unfold " (str/join "," doc-names))]
        (doseq [dn doc-names]
          (write-file! repo (str "src/" dn ".clj") (str "(ns " dn ")\n(def rev " pr-id ")\n")))
        (apply run-stamp! repo req-ids)
        (commit-all! repo msg)
        {:kind :spec+unfold :message msg :action :new-doc-stamped})

      :unfold
      (let [open-list (:open inv)
            open-removable (filter #(= :removed (:status %)) open-list)
            open-stampable (filter #(#{:added :changed :ref :test} (:status %)) open-list)
            esc? (and (seq open-stampable) (< (rng-next-double rng) 0.22))]
        (cond
          (seq open-removable)
          (let [target (rng-pick rng open-removable)
                k (:id target)
                tstr (str "@" (namespace k) "/" (name k))
                msg (str "unfold: remove stale stamp " tstr)]
            (run-stamp! repo tstr)
            (write-file! repo (str "src/clean_p" pr-id ".clj") (str "(ns clean-p" pr-id ")\n"))
            (commit-all! repo msg)
            {:kind :unfold :message msg :action :remove-stamp})

          esc?
          (let [by-doc (group-by #(namespace (:id %)) open-stampable)
                doc (pick-hot-doc rng (sort (keys by-doc)))
                target (first (get by-doc doc))
                k (:id target)
                eid (str "esc-" (namespace k) "-" (name k) "-p" pr-id)
                msg (str "unfold: escalate @" (namespace k) "/" (name k))]
            (write-file! repo (str "escalations/" eid ".medl")
                         (str "[:escalation [#" eid "]\n  [:escalates @" (namespace k) "/" (name k) "]\n"
                              "  \"Witness: input-" pr-id " leaves two readings.\"]\n"))
            (commit-all! repo msg)
            {:kind :unfold :message msg :action :escalate})

          (seq open-stampable)
          (let [by-doc (group-by #(namespace (:id %)) open-stampable)
                doc (pick-hot-doc rng (sort (keys by-doc)))
                doc-open (vec (get by-doc doc))
                ;; Pick 1-3 open reqs from this hot doc (biased to front -> realistic concurrent overlap!)
                picks (vec (take (+ 1 (rng-next-int rng 3))
                                 (if (< (rng-next-double rng) 0.60)
                                   doc-open
                                   (drop (rng-next-int rng (count doc-open)) doc-open))))
                targets (mapv #(str "@" (namespace (:id %)) "/" (name (:id %))) picks)
                msg (str "unfold(" doc "): stamp " (str/join ", " targets))]
            (doseq [p picks]
              (when (or (not-any? #(some #{(:id p)} (:satisfy %)) (:tests inv))
                        (< (rng-next-double rng) 0.35))
                (write-test-case! repo (str "t-u-" doc "-" (name (:id p)) "-p" pr-id)
                                  (str "u-" pr-id) "ok" [(:id p)])))
            (write-file! repo (str "src/" doc "_p" pr-id ".clj") (str "(ns " doc "-p" pr-id ")\n"))
            (apply run-stamp! repo targets)
            (commit-all! repo msg)
            {:kind :unfold :message msg :action :stamp-open})

          :else
          (let [r (pick-hot-req rng inv)
                tstr (str "@" (:doc r) "/" (:id r))
                msg (str "unfold(" (:doc r) "): strengthen and restamp " tstr)]
            (write-test-case! repo (str "t-u-" (:doc r) "-" (:id r) "-p" pr-id)
                              (str "u-" pr-id) "ok" [(:key r)])
            (write-file! repo (str "src/" (:doc r) "_p" pr-id ".clj") (str "(ns " (:doc r) "-p" pr-id ")\n"))
            (run-stamp! repo tstr)
            (commit-all! repo msg)
            {:kind :unfold :message msg :action :restamp})))

      :test
      (let [modify? (and (seq (:tests inv)) (< (rng-next-double rng) 0.30))]
        (if modify?
          (let [hot-d (pick-hot-doc rng (:doc-names inv))
                hot-tests (filter #(some (fn [k] (= hot-d (namespace k))) (:satisfy %)) (:tests inv))
                t (or (rng-pick rng hot-tests) (rng-pick rng (:tests inv)))
                sat-k (first (:satisfy t))
                tname (name (:name t))
                msg (str "test: strengthen " tname " for @" (namespace sat-k) "/" (name sat-k)
                         "\n\n" tname " expected " (:expected t) ", @" (namespace sat-k) "/" (name sat-k)
                         " requires ok-v" pr-id ".")]
            (write-test-case! repo tname (:input t) (str "ok-v" pr-id) (:satisfy t))
            (commit-all! repo msg)
            {:kind :test :message msg :action :modify-test})
          (let [r (pick-hot-req rng inv)
                tname (str "t-p" pr-id "-" (:doc r) "-" (:id r))
                msg (str "test: add " tname " for @" (:doc r) "/" (:id r))]
            (write-test-case! repo tname (str "in-" pr-id) (str "ok-" pr-id) [(:key r)])
            (commit-all! repo msg)
            {:kind :test :message msg :action :add-test})))

      :fix
      (let [r (pick-hot-req rng inv)
            tname (str "t-fix-p" pr-id "-" (:doc r) "-" (:id r))
            msg (str "fix(" (:doc r) "): restore @" (:doc r) "/" (:id r))]
        (write-test-case! repo tname (str "fix-in-" pr-id) (str "fix-ok-" pr-id) [(:key r)])
        (write-file! repo (str "src/fix_p" pr-id ".clj") (str "(ns fix-p" pr-id ")\n"))
        (commit-all! repo msg)
        {:kind :fix :message msg :action :fix})

      :refactor
      (let [msg (str "refactor: restructure module p" pr-id)]
        (write-file! repo (str "src/ref_p" pr-id ".clj") (str "(ns ref-p" pr-id ")\n"))
        (commit-all! repo msg)
        {:kind :refactor :message msg :action :refactor})

      :inspect
      (let [r (pick-hot-req rng inv)
            tstr (str "@" (:doc r) "/" (:id r))
            sat (str/trim (run-stamp! repo "--inspection" tstr))
            msg (str "inspect: verify " tstr)]
        (write-file! repo (str "test/inspections/insp-p" pr-id ".medl")
                     (str "[:inspection [#insp-p" pr-id "]\n  " sat "\n  \"Manual inspection " pr-id ".\"]\n"))
        (commit-all! repo msg)
        {:kind :inspect :message msg :action :inspect})

      :workflow
      (let [msg (str "workflow: tooling note " pr-id)]
        (write-file! repo (str "tools/note-p" pr-id ".txt") (str "tooling note " pr-id "\n"))
        (commit-all! repo msg)
        {:kind :workflow :message msg :action :workflow})

      :docs
      (let [msg (str "docs: update note " pr-id)]
        (write-file! repo (str "docs/note-p" pr-id ".md") (str "# Doc note " pr-id "\n"))
        (commit-all! repo msg)
        {:kind :docs :message msg :action :docs}))))

(def ^:private invariant-rules
  #{:req-id :req-normative :rationale-normative
    :trace-acyclic :trace-satisfy :trace-refines :trace-escalates
    :trace-orphan :trace-orphan-escalation :trace-inspection-current
    :state-format :esc-no-stamp})

(defn- violation-sig [v]
  [(:req v) (:where v) (:message v)])

(defn- added-violations
  "Violations present in `after-vs` that were not present in `before-vs`."
  [before-vs after-vs]
  (let [bset (set (map violation-sig before-vs))]
    (vec (remove #(bset (violation-sig %)) after-vs))))

(defn- expected-open-violation?
  "True when a newly added completeness violation is an expected consequence of
  a valid PR kind (e.g. a `spec` PR opening reqs, an escalating `unfold`, or a
  `test` PR that intentionally modified a recorded test)."
  [pr-kind pr-action v]
  (let [req (:req v)
        msg (str (:message v))]
    (or (and (= pr-kind :spec)
             (or (#{:state-complete :state-complete-removed :trace-covered} req)))
        (and (= pr-kind :unfold) (= pr-action :escalate)
             (= req :state-complete) (str/includes? msg "open as escalated"))
        (and (= pr-kind :test) (= pr-action :modify-test)
             (= req :state-complete) (str/includes? msg "open as test")))))

(defn- open-summary-from-violations
  "Extract exact `bb open` count and status breakdown from `complete-check`
  violations (avoids running a redundant second indexer + analysis pass)."
  [vs]
  (let [open-vs (filter #(#{:state-complete :state-complete-removed} (:req %)) vs)
        statuses (keep #(when-let [[_ st] (re-find #"^open as ([a-z]+)" (str (:message %)))]
                          (keyword st))
                       open-vs)]
    {:open (count open-vs)
     :by-status (frequencies statuses)}))

(defn- summarize-timings [samples]
  (let [bucket (fn [reqs]
                 (cond (< reqs 50) "20-49"
                       (< reqs 100) "50-99"
                       (< reqs 150) "100-149"
                       (< reqs 200) "150-199"
                       (< reqs 300) "200-299"
                       :else "300+"))
        grouped (group-by #(bucket (:reqs %)) samples)]
    (into {}
          (for [[b xs] grouped
                :let [ms (vec (sort (map :ms xs)))
                      n (count ms)
                      mean (/ (reduce + 0.0 ms) n)
                      med (nth ms (quot n 2))
                      p95 (nth ms (min (dec n) (int (* 0.95 n))))]]
            [b {:count n
                :mean-ms (Double/parseDouble (format "%.1f" mean))
                :median-ms (Double/parseDouble (format "%.1f" med))
                :p95-ms (Double/parseDouble (format "%.1f" p95))}]))))

(defn run-sweep-one
  "Run one stochastic growth simulation for given `seed`, `concurrency`, `policy`,
  and `n-prs`."
  [{:keys [seed concurrency policy n-prs]
    :or {n-prs 55}}]
  (let [run-t0 (now-ms)
        rng (Random. (long seed))
        run-name (format "sweep-s%d-c%d-%s" seed concurrency (name policy))
        repo (init-growth-repo! run-name)
        cfg (wf/read-config (str repo))
        areas (:areas cfg)
        init-cc (run-check-complete-edn repo)
        ;; Mutable state via atoms for clean tracking
        state (atom {:next-id 1
                     :open-prs []
                     :main-vs (:violations init-cc)
                     :prs-created 0
                     :prs-merged 0
                     :ci-refused-open 0
                     :ci-false-refusal-open 0
                     :ci-refused-push 0
                     :ci-false-refusal-push 0
                     :ci-false-refusal-rules {}
                     :queue-rejected-change 0
                     :queue-rejected-complete 0
                     :queue-would-reject-strict 0
                     :queue-rejected-rules {}
                     :conflict-prs 0
                     :conflicts-by-area {}
                     :landed-violations-all {}
                     :landed-violations-unexpected {}
                     :landed-violations-ever-seen-by-later-pr {}
                     :open-series []
                     :timings-change []
                     :timings-complete []})
        record-timing! (fn [k reqs ms]
                         (swap! state update k conj {:reqs reqs :ms (Double/parseDouble (format "%.2f" ms))}))
        req-count-now (fn [] (fast-req-count repo))]
    ;; Helper to spawn a new PR branch from current main
    (letfn [(spawn-pr! []
              (let [pr-id (:next-id @state)
                    _ (swap! state #(-> % (update :next-id inc) (update :prs-created inc)))
                    kind (pick-kind rng)
                    ;; 15% stale-open, 15% multi-commit push-while-open, 70% fresh-open 1-commit
                    u (rng-next-double rng)
                    mode (cond (< u 0.15) :stale-open
                               (< u 0.30) :push-while-open
                               :else :fresh-open)
                    bname (str "pr-" pr-id "-" (name kind))
                    _ (git! repo "checkout" "-q" "main")
                    branch-base (head-sha repo)
                    _ (git! repo "checkout" "-q" "-b" bname branch-base)
                    edit-info (apply-pr-edit! repo rng pr-id kind)
                    pr-head (head-sha repo)
                    _ (git! repo "checkout" "-q" "main")
                    ;; For :fresh-open and :push-while-open, CI runs at open now (tip == branch-base)
                    open-check (when (not= mode :stale-open)
                                 (let [r (run-check-change repo {:base branch-base :head pr-head :message (:message edit-info)})]
                                   (record-timing! :timings-change (req-count-now) (:ms r))
                                   r))]
                (if (and open-check (not (:ok? open-check)))
                  ;; Unexpected refusal at fresh open (e.g. broken main debt blocking same-area PR!)
                  (do
                    (swap! state update :ci-refused-open inc)
                    (doseq [rule (:rules open-check)]
                      (swap! state update-in [:landed-violations-ever-seen-by-later-pr rule] (fnil inc 0)))
                    nil)
                  {:id pr-id
                   :branch bname
                   :kind kind
                   :action (:action edit-info)
                   :message (:message edit-info)
                   :branch-base branch-base
                   :head pr-head
                   :mode mode})))

            (attempt-land! [pr]
              (git! repo "checkout" "-q" "main")
              (let [main-tip (head-sha repo)
                    cur-reqs (req-count-now)
                    ;; If :push-while-open, push a second commit onto the PR branch now!
                    pr (if (= :push-while-open (:mode pr))
                         (do
                           (git! repo "checkout" "-q" (:branch pr))
                           (write-file! repo (str "tools/push-p" (:id pr) ".txt")
                                        (str "push " (:id pr) "\n"))
                           ;; Keep docs PRs inside docs/!
                           (when (= :docs (:kind pr))
                             (delete-file! repo (str "tools/push-p" (:id pr) ".txt"))
                             (write-file! repo (str "docs/push-p" (:id pr) ".md")
                                          (str "# Push " (:id pr) "\n")))
                           (let [h2 (commit-all! repo (:message pr))]
                             (git! repo "checkout" "-q" "main")
                             (assoc pr :head h2)))
                         pr)
                    ;; Run CI check if :stale-open (checking at open against current main-tip)
                    ;; or :push-while-open (checking on push against current main-tip)
                    ci-passed?
                    (if (#{:stale-open :push-while-open} (:mode pr))
                      (let [tip-res (run-check-change repo {:base main-tip :head (:head pr) :message (:message pr)})
                            _ (record-timing! :timings-change cur-reqs (:ms tip-res))]
                        (if (:ok? tip-res)
                          true
                          (let [mb (merge-base repo main-tip (:head pr))
                                mb-res (if (= mb main-tip)
                                         tip-res
                                         (run-check-change repo {:base mb :head (:head pr) :message (:message pr)}))
                                false-ref? (:ok? mb-res)]
                            (if (= :stale-open (:mode pr))
                              (do (swap! state update :ci-refused-open inc)
                                  (when false-ref? (swap! state update :ci-false-refusal-open inc)))
                              (do (swap! state update :ci-refused-push inc)
                                  (when false-ref? (swap! state update :ci-false-refusal-push inc))))
                            (if false-ref?
                              (doseq [r (distinct (:rules tip-res))]
                                (swap! state update-in [:ci-false-refusal-rules r] (fnil inc 0)))
                              (doseq [r (distinct (:rules tip-res))]
                                (swap! state update-in [:landed-violations-ever-seen-by-later-pr r] (fnil inc 0))))
                            false)))
                      true)]
                (when ci-passed?
                  (let [record-conflicts!
                        (fn [files]
                          (swap! state update :conflict-prs inc)
                          (doseq [f files
                                  :let [a (or (wf/area-of areas f) :none)]]
                            (swap! state update-in [:conflicts-by-area a] (fnil inc 0))))
                        landed?
                        (case policy
                          :merge
                          (let [mr (git-raw repo "merge" "-q" "--no-ff" (:branch pr)
                                            "-m" (str "Merge pull request #" (:id pr) " from " (:branch pr)))]
                            (if (zero? (:exit mr))
                              true
                              (do (record-conflicts! (unmerged-files repo))
                                  (git! repo "merge" "--abort")
                                  false)))

                          :squash
                          (let [mr (git-raw repo "merge" "-q" "--squash" (:branch pr))]
                            (if (zero? (:exit mr))
                              (do (git! repo "commit" "-q" "--allow-empty" "--no-verify" "-m" (:message pr))
                                  true)
                              (do (record-conflicts! (unmerged-files repo))
                                  (git! repo "reset" "--hard" "HEAD")
                                  (git! repo "clean" "-fdq")
                                  false)))

                          :rebase
                          (do
                            (git! repo "checkout" "-q" (:branch pr))
                            (let [rr (git-raw repo "rebase" "-q" "main")]
                              (if (zero? (:exit rr))
                                (do (git! repo "checkout" "-q" "main")
                                    (git! repo "merge" "-q" "--ff-only" (:branch pr))
                                    true)
                                (let [cs (unmerged-files repo)]
                                  (record-conflicts! cs)
                                  (git! repo "rebase" "--abort")
                                  (git! repo "checkout" "-q" "main")
                                  false))))

                          :queue
                          (let [qbranch (str "queue-" (:id pr))
                                _ (git! repo "checkout" "-q" "-b" qbranch main-tip)
                                mr (git-raw repo "merge" "-q" "--no-ff" (:branch pr)
                                            "-m" (str "Queue merge #" (:id pr)))]
                            (if-not (zero? (:exit mr))
                              (do (record-conflicts! (unmerged-files repo))
                                  (git! repo "merge" "--abort")
                                  (git! repo "checkout" "-q" "main")
                                  (git! repo "branch" "-D" qbranch)
                                  false)
                              (let [qhead (head-sha repo)
                                    cc-change (run-check-change repo {:base main-tip :head qhead :message (:message pr)})
                                    _ (record-timing! :timings-change cur-reqs (:ms cc-change))
                                    cc-comp (run-check-complete-edn repo)
                                    _ (record-timing! :timings-complete cur-reqs (:ms cc-comp))
                                    new-vs (added-violations (:main-vs @state) (:violations cc-comp))
                                    unexpected-vs (remove #(expected-open-violation? (:kind pr) (:action pr) %) new-vs)]
                                (when (and (:ok? cc-change) (empty? unexpected-vs) (seq new-vs))
                                  (swap! state update :queue-would-reject-strict inc))
                                (cond
                                  (not (:ok? cc-change))
                                  (do (swap! state update :queue-rejected-change inc)
                                      (doseq [r (distinct (:rules cc-change))]
                                        (swap! state update-in [:queue-rejected-rules r] (fnil inc 0)))
                                      (git! repo "checkout" "-q" "main")
                                      (git! repo "branch" "-D" qbranch)
                                      false)

                                  (seq unexpected-vs)
                                  (do (swap! state update :queue-rejected-complete inc)
                                      (doseq [r (distinct (map :req unexpected-vs))]
                                        (swap! state update-in [:queue-rejected-rules r] (fnil inc 0)))
                                      (git! repo "checkout" "-q" "main")
                                      (git! repo "branch" "-D" qbranch)
                                      false)

                                  :else
                                  (do (git! repo "checkout" "-q" "main")
                                      (git! repo "merge" "-q" "--ff-only" qbranch)
                                      (git! repo "branch" "-D" qbranch)
                                      {:landed? true :precomputed-cc cc-comp}))))))]
                    (when landed?
                      (let [pre-cc (when (map? landed?) (:precomputed-cc landed?))
                            cc (or pre-cc (run-check-complete-edn repo))
                            new-reqs (req-count-now)
                            _ (when-not pre-cc (record-timing! :timings-complete new-reqs (:ms cc)))
                            {:keys [open by-status]} (open-summary-from-violations (:violations cc))
                            new-vs (added-violations (:main-vs @state) (:violations cc))
                            unexpected-vs (remove #(expected-open-violation? (:kind pr) (:action pr) %) new-vs)]
                        (swap! state (fn [s]
                                       (let [s (-> s
                                                   (update :prs-merged inc)
                                                   (assoc :main-vs (:violations cc))
                                                   (update :open-series conj
                                                           {:merged (inc (:prs-merged s))
                                                            :reqs new-reqs
                                                            :open open
                                                            :by-status by-status}))]
                                         (-> (reduce (fn [st v]
                                                       (update-in st [:landed-violations-all (:req v)] (fnil inc 0)))
                                                     s new-vs)
                                             (as-> st
                                                   (reduce (fn [st2 v]
                                                             (update-in st2 [:landed-violations-unexpected (:req v)] (fnil inc 0)))
                                                           st unexpected-vs))))))))))))]
      ;; Main event loop: keep `concurrency` PRs open while creating up to `n-prs`
      (loop []
        ;; Fill pool up to concurrency
        (while (and (< (:prs-created @state) n-prs)
                    (< (count (:open-prs @state)) concurrency))
          (when-let [pr (spawn-pr!)]
            (swap! state update :open-prs conj pr)))
        (when (seq (:open-prs @state))
          (let [pool (:open-prs @state)
                idx (rng-next-int rng (count pool))
                chosen (nth pool idx)
                rest-pool (into (subvec pool 0 idx) (subvec pool (inc idx)))]
            (swap! state assoc :open-prs rest-pool)
            (attempt-land! chosen)
            (recur))))
      ;; Final summary for this run
      (let [s @state
            wall-ms (Double/parseDouble (format "%.1f" (- (now-ms) run-t0)))
            merged (max 1 (:prs-merged s))
            per-100 (fn [m] (into (sorted-map) (for [[k v] m] [k (Double/parseDouble (format "%.2f" (* 100.0 (/ v merged))))])))
            final-reqs (req-count-now)
            final-docs (fast-doc-count repo)]
        {:seed seed
         :concurrency concurrency
         :policy policy
         :prs n-prs
         :wall-ms wall-ms
         :ms-per-merged-pr (Double/parseDouble (format "%.1f" (/ wall-ms merged)))
         :final-docs final-docs
         :final-reqs final-reqs
         :prs-merged (:prs-merged s)
         :ci-refused-open (:ci-refused-open s)
         :ci-false-refusal-open (:ci-false-refusal-open s)
         :ci-refused-push (:ci-refused-push s)
         :ci-false-refusal-push (:ci-false-refusal-push s)
         :ci-refused-total (+ (:ci-refused-open s) (:ci-refused-push s))
         :ci-false-refusal-total (+ (:ci-false-refusal-open s) (:ci-false-refusal-push s))
         :ci-false-refusal-rules (:ci-false-refusal-rules s)
         :queue-rejected-change (:queue-rejected-change s)
         :queue-rejected-complete (:queue-rejected-complete s)
         :queue-would-reject-strict (:queue-would-reject-strict s)
         :queue-rejected-rules (:queue-rejected-rules s)
         :conflict-prs (:conflict-prs s)
         :conflicts-by-area (:conflicts-by-area s)
         :landed-violations-all (:landed-violations-all s)
         :landed-violations-unexpected (:landed-violations-unexpected s)
         :landed-unexpected-per-100 (per-100 (:landed-violations-unexpected s))
         :landed-all-per-100 (per-100 (:landed-violations-all s))
         :landed-violations-ever-seen-by-later-pr (:landed-violations-ever-seen-by-later-pr s)
         :final-open (or (:open (last (:open-series s))) 0)
         :open-series (:open-series s)
         :timing-summary {:check-change (summarize-timings (:timings-change s))
                          :check-complete (summarize-timings (:timings-complete s))}
         :timings-change (:timings-change s)
         :timings-complete (:timings-complete s)}))))

;; --- single-run persistence, resume & sweep plan ---------------------------

(def ^:private default-sweep-out "docs/workflow-scalability/sweep.edn")

(defn- run-key [m]
  [(:seed m) (:concurrency m) (:policy m) (:prs m)])

(defn- read-edn-lines [path]
  (let [f (io/file path)]
    (if-not (.exists f)
      []
      (->> (str/split-lines (slurp f))
           (remove str/blank?)
           (mapv edn/read-string)))))

(defn- already-recorded? [out-path key-map]
  (let [target (run-key key-map)]
    (boolean (some #(= target (run-key %)) (read-edn-lines out-path)))))

(defn- append-edn-line!
  "Append compact EDN map `m` as one line to `out-path` under an OS file lock,
  skipping if an entry with the same `(run-key m)` is already present."
  [out-path m]
  (let [f (io/file out-path)]
    (io/make-parents f)
    (with-open [raf (RandomAccessFile. f "rw")
                ch  (.getChannel raf)]
      ;; Exclusive OS lock; automatically released when `ch`/`raf` close.
      (.lock ch)
      (let [len (.length raf)
            existing (when (pos? len)
                       (let [bs (byte-array (int len))]
                         (.seek raf 0)
                         (.readFully raf bs)
                         (String. bs "UTF-8")))
            lines (when existing (remove str/blank? (str/split-lines existing)))
            target (run-key m)
            dup? (boolean (some #(= target (run-key (edn/read-string %))) lines))]
        (when-not dup?
          (.seek raf len)
          (when (and (pos? len) (not (str/ends-with? existing "\n")))
            (.write raf (.getBytes "\n" "UTF-8")))
          (.write raf (.getBytes (str (pr-str m) "\n") "UTF-8"))
          true)))))

(defn execute-one-run!
  "Run one growth simulation with resume and locked append to `out-path`."
  [{:keys [seed concurrency policy prs out]}]
  (let [out-path (or out default-sweep-out)
        key-map {:seed seed :concurrency concurrency :policy policy :prs prs}]
    (if (already-recorded? out-path key-map)
      (do
        (println (format "skip (already in %s): seed=%d c=%d policy=%s prs=%d"
                         out-path seed concurrency (name policy) prs))
        {:skipped? true :key key-map})
      (do
        (println (format "run: seed=%d c=%d policy=%s prs=%d -> %s"
                         seed concurrency (name policy) prs out-path))
        (let [res (run-sweep-one {:seed seed :concurrency concurrency :policy policy :n-prs prs})]
          (append-edn-line! out-path res)
          (println (format "  done in %.1fs (%.0fms/merged): merged=%d/%d docs=%d reqs=%d false-ref=%d conflicts=%d unexp-viol=%d open=%d"
                           (/ (:wall-ms res) 1000.0) (:ms-per-merged-pr res)
                           (:prs-merged res) prs (:final-docs res) (:final-reqs res)
                           (:ci-false-refusal-total res) (:conflict-prs res)
                           (reduce + 0 (vals (:landed-violations-unexpected res)))
                           (:final-open res)))
          res)))))

(defn print-sweep-plan
  [{:keys [seeds concurrencies policies prs out]}]
  (doseq [seed seeds
          c concurrencies
          pol policies]
    (println (str "--run --seed " seed
                  " --concurrency " c
                  " --policy " (name pol)
                  " --prs " prs
                  (when out (str " --out " out))))))

(defn run-sweep
  [{:keys [seeds concurrencies policies prs out]
    :or {seeds [42 43]
         concurrencies [1 4 16]
         policies [:merge :squash :rebase :queue]
         prs 55}}]
  (let [out-path (or out default-sweep-out)]
    (doseq [seed seeds
            c concurrencies
            pol policies]
      (execute-one-run! {:seed seed :concurrency c :policy pol :prs prs :out out-path}))
    {:out out-path}))

;; --- CLI -------------------------------------------------------------------

(defn- parse-ints [s]
  (mapv #(Integer/parseInt (str/trim %)) (str/split s #",")))

(defn- parse-args [args]
  (loop [xs args opts {:mode nil
                       :scenarios? false
                       :sweep? false
                       :seeds [42 43]
                       :concurrencies [1 4 16]
                       :policies [:merge :squash :rebase :queue]
                       :prs 55
                       :out nil}]
    (if-let [a (first xs)]
      (case a
        "--scenarios" (recur (rest xs) (assoc opts :scenarios? true))
        "--sweep" (recur (rest xs) (assoc opts :sweep? true))
        "--run" (recur (rest xs) (assoc opts :mode :run))
        "--plan" (recur (rest xs) (assoc opts :mode :plan))
        "--all" (recur (rest xs) (assoc opts :scenarios? true :sweep? true))
        ("--seed" "--seeds") (recur (nnext xs) (assoc opts :seeds (parse-ints (second xs))))
        ("--concurrency" "--concurrencies") (recur (nnext xs) (assoc opts :concurrencies (parse-ints (second xs))))
        ("--policy" "--policies") (recur (nnext xs) (assoc opts :policies (mapv #(keyword (str/trim %)) (str/split (second xs) #","))))
        "--prs" (recur (nnext xs) (assoc opts :prs (Integer/parseInt (second xs))))
        "--out" (recur (nnext xs) (assoc opts :out (second xs)))
        (throw (ex-info (str "Unknown option: " a) {:arg a})))
      opts)))

(defn -main [& args]
  (let [opts (parse-args args)]
    (cond
      (= :plan (:mode opts))
      (do (print-sweep-plan opts) 0)

      (= :run (:mode opts))
      (do (execute-one-run! {:seed (first (:seeds opts))
                             :concurrency (first (:concurrencies opts))
                             :policy (first (:policies opts))
                             :prs (:prs opts)
                             :out (:out opts)})
          0)

      :else
      (let [opts (if (and (not (:scenarios? opts)) (not (:sweep? opts)))
                   (assoc opts :scenarios? true)
                   opts)]
        (when (:scenarios? opts)
          (let [scens (run-all-scenarios)]
            (println "\n=== Scenario Summary ===")
            (doseq [{:keys [id name classification]} scens]
              (println (format "  %-4s %-15s %s" (clojure.core/name id) (str classification) name)))
            (when-let [out-path (:out opts)]
              (let [f (io/file out-path)]
                (io/make-parents f)
                (spit f (with-out-str (pprint/pprint {:scenarios scens}))))
              (println (str "\nWrote scenarios to " out-path)))))
        (when (:sweep? opts)
          (run-sweep opts))
        0))))
