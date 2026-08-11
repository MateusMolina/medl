;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.golden-test
  "Runner-agnostic golden corpus (spec: @disc009/art-golden). The corpus under
  `test/golden/` is plain data — this namespace is one thin driver over it, so
  the fixtures outlive any single implementation. Three case shapes, discovered
  by the files a case directory contains:

    input.medl + expected.edn   a *document* case: (= (parse input) expected)
    cases.edn                   a *permutation* vector: per case, parse :input and
                                compare the first block matching :expect's tag,
                                or assert the emitted :diagnostics set
    *.medl + expected.edn       a *workspace* case: build the index over every
                                doc, assert each \"doc/ref\" resolution (subset)"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.java.io :as io]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [medl.parser :as p]
            [medl.query :as q]
            [medl.analyze :as a]))

(def ^:private root (io/file "test" "golden"))

(defn- read-edn [f] (edn/read-string (slurp f)))

(defn- medl-files
  "Every `.medl` file under `dir`, recursively, as {relative-path File}."
  [dir]
  (into {}
        (for [f (file-seq dir)
              :when (and (.isFile f) (str/ends-with? (.getName f) ".medl"))]
          [(-> (.relativize (.toPath dir) (.toPath f)) str (str/replace "\\" "/")) f])))

;; --- document case ---------------------------------------------------------

(defn- run-document [dir]
  (let [got (p/normalize (p/parse (slurp (io/file dir "input.medl"))))
        exp (p/normalize (read-edn (io/file dir "expected.edn")))]
    (is (= exp got) (str "document case " (.getName dir)))))

;; --- permutation case ------------------------------------------------------

(defn- first-of-tag
  "The first block in `tree` whose tag = `tag` (the tree itself included)."
  [tree tag]
  (first (q/blocks tree tag)))

(defn- run-cases [file]
  (doseq [{:keys [name input expect diagnostics]} (read-edn file)]
    (testing (str (.. file getParentFile getName) "/" name)
      (if (some? diagnostics)
        (let [idx  (a/index "case.medl" input)
              msgs (set (map :message (a/diagnostics idx {(:basename idx) [{:uri "case.medl" :index idx}]})))]
          (is (every? (fn [d] (some #(str/includes? % (clojure.core/name d)) msgs)) diagnostics)
              (str "diagnostics for " name " — got " msgs)))
        (let [tree (p/normalize (p/parse input))
              got  (first-of-tag tree (first expect))]
          (is (= (p/normalize expect) got) (str "case " name)))))))

;; --- workspace case --------------------------------------------------------

(defn- build-workspace
  "{basename -> [{:uri :index}]} over every `.medl` under `dir`."
  [dir]
  (reduce (fn [ws [rel f]]
            (let [idx (a/index rel (slurp f))]
              (update ws (:basename idx) (fnil conj []) {:uri rel :index idx})))
          {} (medl-files dir)))

(defn- run-workspace [dir]
  (let [ws  (build-workspace dir)
        exp (read-edn (io/file dir "expected.edn"))]
    (doseq [[doc refs] exp
            [ref-str want] refs]
      (testing (str (.getName dir) " " doc " " ref-str)
        (let [idx    (:index (first (filter #(= doc (:uri %)) (mapcat val ws))))
              target (-> (p/parse ref-str) (q/blocks :ref) first q/children first)
              got    (a/resolve-target idx ws target)]
          (is (= want (select-keys got (keys want)))
              (str ref-str " → " got)))))))

;; --- discovery -------------------------------------------------------------

(defn- case-dirs [] (filter #(.isDirectory %) (.listFiles root)))

(deftest golden-corpus
  (when (.isDirectory root)
    (doseq [dir (sort-by #(.getName %) (case-dirs))]
      (let [files (into #{} (map #(.getName %)) (.listFiles dir))]
        (cond
          (contains? files "cases.edn")     (run-cases (io/file dir "cases.edn"))
          (and (contains? files "input.medl")
               (contains? files "expected.edn")) (run-document dir)
          (contains? files "expected.edn")  (run-workspace dir)
          :else (is false (str "golden case " (.getName dir) " has no recognised shape")))))))
