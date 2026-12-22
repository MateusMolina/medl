(ns medl.ci
  "The merge-result gate CI runs beside `bb check-change`, so that two changes
  that are each sound cannot make an unsound main line (@workflow/check-merge-result)."
  (:require [babashka.process :as p]
            [clojure.edn :as edn]
            [clojure.string :as str]))

(def open-work
  "Rules of the completeness gate that report work a change may leave open
  for a later one: requirements waiting for their unfold, requirements not yet
  covered, inspections a reword made stale."
  #{:state-complete :state-complete-removed :trace-covered :trace-inspection-current})

(defn- violation-key [v] (select-keys v [:req :id :where]))

(defn new-violations
  "The violations of `after` that `before` does not hold, other than open work."
  [before after]
  (let [seen (set (map violation-key before))]
    (vec (remove #(or (open-work (:req %)) (seen (violation-key %))) after))))

(defn- complete-at
  "The completeness gate's violations in `dir`, as EDN."
  [dir]
  (let [{:keys [out err]} (p/sh {:dir dir} "bb" "check-complete" "--edn")]
    (if (str/blank? out)
      (throw (ex-info (str "check-complete gave no EDN in " dir) {:err err}))
      (edn/read-string out))))

(defn check-merge-result-cmd
  "`bb check-merge-result --base <rev>`: fail when the working tree (a merge
  result) has completeness violations, other than open work, that `<rev>` has not."
  [& args]
  (let [base (second (drop-while #(not= "--base" %) args))
        root (str/trim (:out (p/sh "git" "rev-parse" "--show-toplevel")))
        tmp  (str (System/getProperty "java.io.tmpdir") "/medl-merge-base-" (System/currentTimeMillis))]
    (if-not base
      (do (binding [*out* *err*] (println "usage: bb check-merge-result --base <rev>")) 2)
      (try
        (p/sh {:dir root} "git" "worktree" "add" "-q" "--detach" tmp base)
        (let [vs (new-violations (complete-at tmp) (complete-at root))]
          (binding [*out* *err*]
            (doseq [{:keys [req where message]} vs]
              (println (str "check-merge-result: error  @workflow/" (name req) "  " where "  " message))))
          (if (seq vs) 1 0))
        (finally
          (p/sh {:dir root} "git" "worktree" "remove" "--force" tmp))))))
