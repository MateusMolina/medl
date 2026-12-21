;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns mutant-case
  "Checks a pull request that hardens the corpus against surviving mutants
  (CONTRIBUTING.md, \"Kill a mutant\"), so that it can land without anyone
  reading code: bb check-mutant-case --base <rev> '<mutant key>' …

  Each key is a mutant as `bb mutate --edn` names it, {:file :fn :desc :form
  :nth}. The change from the merge base of <rev> and HEAD passes when:
    - it changes files under test/corpus/ only;
    - it removes or changes no case of the corpus, and adds at least one;
    - the corpus at HEAD kills each mutant, and the corpus at the merge base
      lets each survive.
  The implementation is HEAD's throughout: only test/corpus/ is swapped for
  the second run, and put back after it. Exits 0 when the change passes, 1
  when it does not."
  (:require [babashka.process :as proc]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [medl.workflow :as wf]))

(defn- git [& args]
  (str/trim (:out (apply proc/shell {:out :string} "git" args))))

(defn- corpus []
  (set (wf/corpus-tests "." (:areas (edn/read-string (slurp "workflow.edn"))))))

(defn- mutant
  "0 killed, 1 survived, 2 cannot judge (bb mutate --mutant)."
  [k]
  (:exit (proc/shell {:continue true} "bb" "mutate" "--mutant" k)))

(defn -main [& args]
  (let [[_ base & ks] (if (= "--base" (first args)) args (cons nil (cons "origin/main" args)))
        mb (git "merge-base" base "HEAD")
        changed (remove str/blank? (str/split-lines (git "diff" "--name-only" mb "HEAD")))
        outside (remove #(str/starts-with? % "test/corpus/") changed)
        problems (atom [])
        fail! #(swap! problems conj %)]
    (when (empty? ks) (fail! "name at least one mutant: 'Mutant: {:file … :fn … :desc … :form … :nth …}'"))
    (when (seq outside) (fail! (str "changes files outside test/corpus/: " (str/join " " outside))))
    (when (and (seq ks) (empty? outside))
      (let [head (corpus)
            killed (into {} (for [k ks] [k (mutant k)]))
            _ (proc/shell "git" "restore" "--source" mb "--" "test/corpus")
            [before survived] (try [(corpus) (into {} (for [k ks] [k (mutant k)]))]
                                   (finally (proc/shell "git" "restore" "--source" "HEAD" "--" "test/corpus")))
            gone (remove head before)]
        (doseq [t gone] (fail! (str "removes or changes the case " (:id t))))
        (when (empty? (remove before head)) (fail! "adds no case"))
        (doseq [k ks]
          (case (int (killed k))
            0 (case (int (survived k))
                1 nil
                0 (fail! (str "the mutant does not survive the corpus without this change: " k))
                (fail! (str "cannot judge the mutant without this change (bb mutate --mutant says why): " k)))
            1 (fail! (str "the corpus with this change does not kill the mutant: " k))
            (fail! (str "cannot judge the mutant (bb mutate --mutant says why): " k))))))
    (if (empty? @problems)
      (do (println "ok:" (count ks) "mutant(s) killed by the cases this change adds") 0)
      (do (doseq [p @problems] (println "-" p)) 1))))
