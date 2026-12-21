;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns contribution
  "Checks for the pull requests from outside that a machine can judge
  (CONTRIBUTING.md, \"Ways in\"), so that they can land without a long review.
  Each compares HEAD with the merge base of --base <rev> (default origin/main)
  and HEAD, swapping test/corpus/ or src/ out of the working tree and back, so
  it refuses to run while either holds uncommitted changes.

  bb check-mutant-case [--base <rev>] '<mutant key>' …
    Corpus cases that kill surviving mutants. Each key is a mutant as
    `bb mutate --edn` names it, {:file :fn :desc :form :nth}. Passes when the
    change touches test/corpus/ only, removes or changes no case and adds one,
    and the corpus at HEAD kills each mutant that the corpus at the merge base
    lets survive (the implementation is HEAD's throughout).

  bb check-fix [--base <rev>]
    A small fix: a change to src/ with the corpus cases that show what it
    restores. Passes when the change touches src/ and test/corpus/ only,
    changes at most `fix-lines` lines of src/, removes or changes no case and
    adds one, every case passes at HEAD, and with the merge base's src/ the
    added cases, and only they, fail.

  Each exits 0 when the change passes, 1 when it does not."
  (:require [babashka.process :as proc]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [medl.workflow :as wf]))

(def fix-lines
  "The most lines of src/, added and removed, that a fix from outside changes."
  40)

(defn- git [& args]
  (str/trim (:out (apply proc/shell {:out :string} "git" args))))

(defn- corpus
  "The corpus's tests in the working tree, each {:id :satisfy :digest}."
  []
  (set (wf/corpus-tests "." (:areas (edn/read-string (slurp "workflow.edn"))))))

(defn- with-source
  "Call `f` with `path` as the revision `rev` holds it, then put HEAD's back."
  [rev path f]
  (proc/shell "git" "restore" "--source" rev "--" path)
  (try (f) (finally (proc/shell "git" "restore" "--source" "HEAD" "--" path))))

(def ^:private runner
  ;; bb -e runner: run the conformance corpus and print, as its last line, the
  ;; contexts of every failure or error, innermost first. The document and
  ;; workspace runners call no `testing`: they are wrapped so that a failure
  ;; names their directory, as the corpus index does.
  "(require 'clojure.test 'medl.corpus-test)
   (doseq [v ['medl.corpus-test/run-document 'medl.corpus-test/run-workspace]
           :let [v (resolve v)] :when v]
     (alter-var-root v (fn [f] (fn [dir] (clojure.test/testing (.getName dir) (f dir))))))
   (def failed (atom []))
   (alter-var-root #'clojure.test/report
     (fn [f] (fn [m]
               (when (#{:fail :error} (:type m)) (swap! failed conj (vec clojure.test/*testing-contexts*)))
               (f m))))
   (binding [clojure.test/*test-out* (java.io.StringWriter.)]
     (clojure.test/run-tests 'medl.corpus-test))
   (prn @failed)")

(defn- failing
  "The ids of the corpus tests that fail in the working tree, given the ids
  `ids` the corpus has; :unnamed for a failure no test id names."
  [ids]
  (let [{:keys [out]} (proc/shell {:out :string :continue true} "bb" "-e" runner)
        names (into {} (map (fn [id] [(subs (str id) 1) id])) ids)
        name-of (fn [c] (or (names c) (names (first (str/split c #" ")))))]
    (set (for [contexts (or (some-> (last (str/split-lines out)) edn/read-string) [[]])]
           (or (some name-of contexts) :unnamed)))))

(defn- changes
  "What the change from the merge base of `base` to HEAD touches."
  [base]
  (let [mb (git "merge-base" base "HEAD")
        numstat (for [l (str/split-lines (git "diff" "--numstat" mb "HEAD")) :when (not (str/blank? l))
                      :let [[a d p] (str/split l #"\t")]]
                  {:path p :lines (+ (or (parse-long a) 0) (or (parse-long d) 0))})]
    {:mb mb
     :paths (map :path numstat)
     :src-lines (reduce + 0 (map :lines (filter #(str/starts-with? (:path %) "src/") numstat)))}))

(defn- dirty []
  (seq (remove str/blank? (str/split-lines (git "status" "--porcelain" "--" "src" "test/corpus")))))

(defn- case-changes
  "The corpus at HEAD, and the problems with the cases it removes, changes or
  adds against the merge base `mb`."
  [mb]
  (let [head (corpus)
        before (with-source mb "test/corpus" corpus)
        added (remove before head)]
    {:head head
     :added (set (map :id added))
     :problems (cond-> (mapv #(str "removes or changes the case " (:id %)) (remove head before))
                 (empty? added) (conj "adds no case"))}))

(defn- verdict [ok problems]
  (if (empty? problems)
    (do (println "ok:" ok) 0)
    (do (doseq [p problems] (println "-" p)) 1)))

(defn- args-of [args]
  (if (= "--base" (first args)) [(second args) (nnext args)] ["origin/main" args]))

(defn- mutant
  "0 killed, 1 survived, 2 cannot judge (bb mutate --mutant)."
  [k]
  (:exit (proc/shell {:continue true} "bb" "mutate" "--mutant" k)))

(defn mutant-case [& args]
  (let [[base ks] (args-of args)
        {:keys [mb paths]} (changes base)
        outside (remove #(str/starts-with? % "test/corpus/") paths)]
    (cond
      (dirty) (verdict nil ["src/ or test/corpus/ has uncommitted changes: commit or stash them first"])
      (empty? ks) (verdict nil ["name at least one mutant: 'Mutant: {:file … :fn … :desc … :form … :nth …}'"])
      (seq outside) (verdict nil [(str "changes files outside test/corpus/: " (str/join " " outside))])
      :else
      (let [{:keys [problems]} (case-changes mb)
            killed (into {} (for [k ks] [k (mutant k)]))
            survived (with-source mb "test/corpus" #(into {} (for [k ks] [k (mutant k)])))]
        (verdict (str (count ks) " mutant(s) killed by the cases this change adds")
                 (into problems
                       (for [k ks
                             :let [p (case (int (killed k))
                                       0 (case (int (survived k))
                                           1 nil
                                           0 "the mutant does not survive the corpus without this change"
                                           "cannot judge the mutant without this change (bb mutate --mutant says why)")
                                       1 "the corpus with this change does not kill the mutant"
                                       "cannot judge the mutant (bb mutate --mutant says why)")]
                             :when p]
                         (str p ": " k))))))))

(defn fix [& args]
  (let [[base] (args-of args)
        {:keys [mb paths src-lines]} (changes base)
        outside (remove #(or (str/starts-with? % "src/") (str/starts-with? % "test/corpus/")) paths)]
    (cond
      (dirty) (verdict nil ["src/ or test/corpus/ has uncommitted changes: commit or stash them first"])
      (seq outside) (verdict nil [(str "changes files outside src/ and test/corpus/: " (str/join " " outside))])
      (not-any? #(str/starts-with? % "src/") paths) (verdict nil ["changes nothing in src/"])
      (> src-lines fix-lines) (verdict nil [(str "changes " src-lines " lines of src/, more than " fix-lines)])
      :else
      (let [{:keys [head added problems]} (case-changes mb)
            ids (set (map :id head))
            after (failing ids)
            before (with-source mb "src" #(failing ids))]
        (verdict (str (count added) " case(s) that fail without the fix and pass with it")
                 (cond-> problems
                   (seq after) (conj (str "fails with the fix: " (str/join " " (sort-by str after))))
                   (seq (remove before added)) (conj (str "passes without the fix, so it does not show the bug: "
                                                          (str/join " " (sort-by str (remove before added)))))
                   (seq (remove added before)) (conj (str "fails on the base too, so the check cannot judge: "
                                                          (str/join " " (sort-by str (remove added before)))))))))))
