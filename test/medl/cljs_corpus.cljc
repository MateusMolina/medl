;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.cljs-corpus
  "Implementation test of the ClojureScript build of medl.parser, medl.query,
  medl.analyze and medl.queries, whose `:cljs` branches no conformance case
  reaches: every input of the conformance corpus must give in JavaScript what it
  gives here.

  `bb test-cljs` runs it in two halves. The `:clj` half, under babashka, writes
  what this build gives for every `:input` of a parse or highlight case, every
  `input.medl`, and every workspace and query case, queried. The `:cljs` half, compiled for node,
  computes the same and compares.

  Two differences belong to the host and are allowed: an `:error` block's
  message and an `:unreadable` diagnostic's data come from the host's EDN
  reader, so only their presence is compared; and an EDN character, which
  JavaScript has no type for, reads as a string of one character, so adjacent
  strings are merged before comparing (medl.parser/normalize)."
  (:require [clojure.walk :as w]
            [medl.parser :as p]
            [medl.analyze :as a]
            [medl.queries :as qs]
            #?@(:clj [[clojure.edn :as edn]
                      [clojure.string :as str]
                      [babashka.fs :as fs]]
                :cljs [[cljs.reader :as edn]])))

(defn- workspace
  "The queried workspace of `files`, [[path text] …]."
  [files]
  (qs/queried-workspace
   (a/resolve-workspace (mapv (fn [[rel s]] (into [:doc [:path rel]] (rest (:tree (p/parse* s))))) files))))

(defn- parsed [s]
  (let [{:keys [tree diagnostics]} (p/parse* s)]
    {:tree (p/normalize tree) :diags diagnostics}))

(defn- host-free
  "`x` with what the host's EDN reader decides left out, and adjacent strings merged."
  [x]
  (w/postwalk (fn [v] (cond (and (vector? v) (= :message (first v)) (= 2 (count v))) [:message '_]
                            (and (map? v) (= :unreadable (:kind v))) (assoc v :data '_)
                            (and (vector? v) (keyword? (first v))) (p/normalize v)
                            :else v))
              x))

#?(:clj
   (defn -main
     "Write what this build gives for every input of `corpus` to `out`."
     [corpus out]
     (let [rd #(edn/read-string {:default tagged-literal} (slurp (str %)))
           inputs (concat
                   (for [f (sort (map str (fs/glob corpus "**/{cases,highlight}.edn")))
                         :let [x (rd f)]
                         c (if (map? x) (:cases x) x) :when (string? (:input c))]
                     (:input c))
                   (for [f (sort (map str (fs/glob corpus "**/input.medl")))] (slurp f)))
           ws (for [d (sort (map str (fs/list-dir corpus)))
                    :when (and (fs/exists? (fs/path d "expected.edn")) (not (fs/exists? (fs/path d "input.medl"))))
                    :let [files (vec (sort-by first (for [f (fs/glob d "**.medl")]
                                                      [(str/replace (str (fs/relativize d f)) "\\" "/") (slurp (str f))])))]
                    :when (seq files)]
                {:dir (str (fs/file-name d)) :files files :res (workspace files)})
           qws (for [f (sort (map str (fs/glob corpus "**/query.edn")))
                     c (rd f)
                     :let [files (vec (sort-by first (:files c)))]]
                 {:dir (str (fs/file-name (fs/parent f)) "/" (:name c)) :files files :res (workspace files)})]
       (fs/create-dirs (fs/parent out))
       (spit out (pr-str {:parse (mapv #(assoc (parsed %) :src %) (distinct inputs)) :ws (vec (concat ws qws))}))))

   :cljs
   (defn -main
     "Compare what this build gives for every input `file` holds with what it says."
     [file]
     (let [{:keys [parse ws]} (edn/read-string {:default tagged-literal} (.readFileSync (js/require "fs") file "utf8"))
           fails (concat
                  (for [{:keys [src] :as want} parse
                        :let [got (parsed src)]
                        :when (not= (host-free (dissoc want :src)) (host-free got))]
                    {:src src :want (dissoc want :src) :got got})
                  (for [{:keys [dir files res]} ws
                        :let [got (workspace files)]
                        :when (not= (host-free res) (host-free got))]
                    {:workspace dir :want res :got got}))]
       (doseq [f fails] (prn f))
       (println (str (count parse) " inputs, " (count ws) " workspaces: " (count fails) " differ"))
       (js/process.exit (if (seq fails) 1 0)))))

#?(:cljs (set! *main-cli-fn* -main))
