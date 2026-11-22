;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.cli
  "The `medl` command line (spec: @cli).

  Usage:
    medl parse <file>    print the file's document as EDN; diagnostics go to stderr

  The specification workflow's tools (@workflow) are not part of it: they are
  bb tasks (`bb check-commit`, `bb open`, `bb trace`, `bb index`,
  `bb impl-test`) over medl.workflow.

  Under babashka this is `bb medl <subcommand> …`."
  (:require [medl.parser :as p]))

(def ^:private usage "usage: medl parse <file>")

(defn- fail
  "Write `msg` to stderr and give the usage-error status (@cli/usage)."
  [msg]
  (binding [*out* *err*] (println msg))
  2)

(defn parse-cmd
  "Print the document of the file at `in` as EDN to stdout (@cli/parse), and
  each diagnostic of severity `:warning` or `:error` the parser reports to
  stderr (@cli/diagnostics)."
  [in]
  (if-let [src (try (slurp in) (catch Exception _ nil))]
    (let [{:keys [tree diagnostics]} (p/parse* src)]
      (binding [*out* *err*]
        (doseq [{:keys [line col severity kind data]} diagnostics
                :when (#{:error :warning} severity)]
          (println (str in ":" (inc line) ":" (inc col) ": " (name severity) ": " (name kind) " " data))))
      (prn tree)
      0)
    (fail (str "medl: cannot read " in))))

(defn run
  "Run one `medl` command line; returns its exit status."
  [& args]
  (if (and (= "parse" (first args)) (= 2 (count args)))
    (parse-cmd (second args))
    (fail usage)))

(defn -main [& args]
  (let [code (apply run args)]
    (when (pos? code)
      (System/exit code))))
