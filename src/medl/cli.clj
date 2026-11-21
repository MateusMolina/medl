;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.cli
  "The `medl` command-line front door.

  Usage:
    medl parse <in.medl>                           print the EDN tree

  The specification workflow's tools (@workflow) are not part of it: they are
  bb tasks (`bb check-commit`, `bb open`, `bb trace`, `bb index`,
  `bb impl-test`) over medl.workflow.

  Under babashka this is `bb medl <subcommand> …`."
  (:require [clojure.edn :as edn]))

(defn- compile-input
  "Read an input path into a compiled medl tree: a `.medl`/`.md` source is
  parsed, a `.clj`/`.edn` file is read as an already-compiled tree."
  [in]
  (let [src (slurp in)]
    (if (re-find #"\.(medl|md)$" in)
      ((requiring-resolve 'medl.parser/parse) src)
      (edn/read-string src))))

(defn parse-cmd [& args]
  (if-let [in (first args)]
    (do (prn (compile-input in)) 0)
    (do (binding [*out* *err*] (println "usage: medl parse <in.medl>")) 2)))

(defn run
  "Run one `medl` command line; returns its exit code."
  [& [sub & args]]
  (case sub
    "parse"  (apply parse-cmd args)
    (do (binding [*out* *err*]
          (println "usage: medl parse <in.medl>"))
        2)))

(defn -main [& args]
  (let [code (apply run args)]
    (when (and (integer? code) (pos? code))
      (System/exit code))))
