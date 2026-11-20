;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.parser-gen-test
  "Generative tests of the parser: for any input it returns a tree
  (@parser/parse-total) that satisfies every requirement of @tree
  (@parser/parse-valid). An implementation test: the corpus checks these
  requirements on chosen inputs; this one throws random medl-like text at the
  parser, and shrinks a failure to a small input.

  `MEDL_GEN_TRIALS` sets the number of inputs (default 300) and
  `MEDL_GEN_SEED` the seed, to replay a failure."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.edn :as edn]
            [medl.parser :as p]))

;; --- what a tree must satisfy (@tree) -----------------------------------------

(defn- block? [x] (and (vector? x) (keyword? (first x))))
(defn- attrs [b] (if (map? (second b)) (second b) {}))
(defn- kids [b] (if (map? (second b)) (drop 2 b) (rest b)))

(defn- blocks
  "Every block of the tree, in document order: children, not attribute values."
  [t]
  (tree-seq block? #(filter block? (kids %)) t))

(defn- violations
  "The @tree requirements `t` breaks, as keywords."
  [t]
  (let [bs  (blocks t)
        ids (keep (comp :id attrs) bs)]
    (cond-> []
      (not (and (block? t) (= :doc (first t))))                     (conj :tree/tree-root)
      (some (fn [b] (some map? (kids b))) bs)                         (conj :tree/block-map)
      (some #(not (and (keyword? %) (nil? (namespace %)))) ids)      (conj :tree/id-keyword)
      (not= (count ids) (count (set ids)))                            (conj :tree/id-unique)
      (contains? (attrs t) :id)                                       (conj :tree/doc-identity)
      (some (fn [b] (and (= :ref (first b)) (not-any? keyword? (kids b)))) bs) (conj :tree/ref-shape)
      (some (fn [b] (< 1 (count (filter #(and (block? %) (= :h (first %))) (kids b))))) bs)
      (conj :tree/head-one)
      (not= t (try (edn/read-string {:default tagged-literal} (pr-str t))
                   (catch Exception _ ::unreadable)))                 (conj :tree/tree-plain))))

;; --- medl-like text -------------------------------------------------------------

(def ^:private fragment
  "Pieces of medl: markers, brackets, shorthands, delimiters and plain words, so
  random sequences hit the parser's edge cases rather than plain prose."
  (gen/one-of
   [(gen/elements ["# " "## " "### " "- " "* " "1. " "3. " "> " ">" "| " " |" "|---|"
                   "[:x" "[:x]" "[:p] " "[:sec {#s}] " "[:def- " "[:h \"a\"]" "[:ref]" "[:ref \"r\"]"
                   "[" "]" "{" "}" "(" ")" "{#a}" "{#a" "#a" "#b" ".f" "{:id :a/b}" "{:id \"s\"}"
                   "{:k 1}" "{:k}" "{x y}" "{}" "'{:a 1}" "@a" "@d/a" "[@a @b]" "|pl" "|\"x\""
                   "`" "``" "$" "$$" "```" "```clj" "*" "**" "_" "__" "~~" "\\" "\\*" "!(" "!(f)"
                   ";;" ";; c" ";" "\"" ":k" ":id" "#inst" "#{1}" "#_" "##Inf"
                   " " "  " "    " "\t" "\n" "\n" "\n" "\n\n" "text" "word" "a" "b"])
    (gen/fmap str gen/char-ascii)]))

(def ^:private medl-text
  (gen/fmap #(apply str %) (gen/vector fragment 0 40)))

;; --- the property ----------------------------------------------------------------

(def ^:private parses-to-a-valid-tree
  (prop/for-all [src medl-text]
    (let [t (try (p/parse src) (catch Throwable e e))]
      (and (not (instance? Throwable t)) (empty? (violations t))))))

(defn- env-long [k default]
  (or (some-> (System/getenv k) parse-long) default))

(deftest any-input-gives-a-valid-tree
  (let [seed (env-long "MEDL_GEN_SEED" (System/currentTimeMillis))
        r    (tc/quick-check (env-long "MEDL_GEN_TRIALS" 300) parses-to-a-valid-tree :seed seed)]
    (is (:pass? r)
        (let [src (-> r :shrunk :smallest first)
              t   (try (p/parse src) (catch Throwable e e))]
          (str "seed " seed ", smallest failing input " (pr-str src) ": "
               (if (instance? Throwable t) (str "threw " (ex-message t)) (str "breaks " (violations t) " in " (pr-str t))))))))
