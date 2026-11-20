;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.cli
  "The `medl` command-line front door.

  Subcommands dispatch to *downstream consumers* of the compiled tree. `render`
  selects a renderer **backend** by output format (`--to`); the core knows
  nothing about any specific backend beyond the `renderers` registry, so new
  formats (pdf, …) register here without the parser/analyzer ever depending on
  them — the pluggable-renderer split from the disc003 discussion (issue 1).

  Usage:
    medl render <in.medl…> [--to html] [-o out] [--show-comments]
                                                   compile + render each input
    medl parse  <in.medl>                          print the EDN tree
    medl check-commit <msg-file>                   check a commit against the
                                                   workflow (@workflow/kinds)
    medl open [--since <rev>] [--edn]              requirements open since the
                                                   last deflate (@workflow/open)
    medl trace [--edn]                             traceability violations
                                                   (@workflow/traceability)
    medl index                                     the spec + corpus relation
                                                   graph as EDN

  Under babashka this is `bb medl <subcommand> …`."
  (:require [clojure.string :as str]
            [clojure.edn :as edn]))

;; output format -> a (fn [tree opts] -> string) renderer backend. A backend is
;; resolved lazily so `medl parse` needs neither the renderer nor its deps.
(def ^:private renderers
  {"html" (fn [tree opts] ((requiring-resolve 'medl.render/render) tree opts))})

(defn- compile-input
  "Read an input path into a compiled medl tree: a `.medl`/`.md` source is
  parsed, a `.clj`/`.edn` file is read as an already-compiled tree."
  [in]
  (let [src (slurp in)]
    (if (re-find #"\.(medl|md)$" in)
      ((requiring-resolve 'medl.parser/parse) src)
      (edn/read-string src))))

(defn- default-out [in fmt]
  (str/replace in #"\.[^.]+$" (str "." fmt)))

(defn- parse-render-args
  "Split `render` args into {:inputs [..] :to fmt :out o :show-comments b}.
  Flags: --to/-t <format> (default html), -o/--out <file> (only with a single
  input), --show-comments (render `;;` notes, which are dropped by default)."
  [args]
  (loop [args args, acc {:inputs [] :to "html" :out nil}]
    (if (empty? args)
      acc
      (let [[a & more] args]
        (case a
          ("--to" "-t")  (recur (rest more) (assoc acc :to (first more)))
          ("-o" "--out") (recur (rest more) (assoc acc :out (first more)))
          "--show-comments" (recur more (assoc acc :show-comments true))
          (recur more (update acc :inputs conj a)))))))

(defn render-cmd [& args]
  (let [{:keys [inputs to out show-comments]} (parse-render-args args)
        backend (get renderers to)]
    (cond
      (empty? inputs)
      (do (binding [*out* *err*]
            (println "usage: medl render <in.medl…> [--to html] [-o out] [--show-comments]"))
          2)

      (nil? backend)
      (do (binding [*out* *err*]
            (println (str "unknown output format: " to
                          " (known: " (str/join ", " (sort (keys renderers))) ")")))
          2)

      (and out (> (count inputs) 1))
      (do (binding [*out* *err*]
            (println "-o/--out takes a single input; drop it to render many"))
          2)

      :else
      (do (doseq [in inputs]
            (let [dest (or out (default-out in to))]
              (spit dest (backend (compile-input in) (cond-> {} show-comments (assoc :show-comments true))))
              (println "wrote" dest)))
          0))))

(defn parse-cmd [& args]
  (if-let [in (first args)]
    (do (prn (compile-input in)) 0)
    (do (binding [*out* *err*] (println "usage: medl parse <in.medl>")) 2)))

(defn -main [& [sub & args]]
  (let [code (case sub
               "render" (apply render-cmd args)
               "parse"  (apply parse-cmd args)
               "check-commit" ((requiring-resolve 'medl.workflow/check-commit) (first args))
               "open"   (apply (requiring-resolve 'medl.workflow/open-cmd) args)
               "trace"  (apply (requiring-resolve 'medl.workflow/trace-cmd) args)
               "index"  (apply (requiring-resolve 'medl.workflow/index-cmd) args)
               (do (binding [*out* *err*]
                     (println "usage: medl <render|parse|check-commit|open|trace|index> …"))
                   2))]
    (when (and (integer? code) (pos? code))
      (System/exit code))))