;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.parser-gen-test
  "Generative tests of the parser: for any input it returns a document
  (@parser/parse-total), a block of tag `:doc` that prints as EDN and reads
  back as an equal value (@block/document, @block/edn-value). An implementation
  test: the corpus checks the parser on chosen inputs; this one throws random
  medl-like text at it, and shrinks a failure to a small input.

  `MEDL_GEN_TRIALS` sets the number of inputs (default 300) and
  `MEDL_GEN_SEED` the seed, to replay a failure."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.edn :as edn]
            [medl.parser :as p]))

;; --- what a document must satisfy ---------------------------------------------

(defn- block? [x] (and (vector? x) (keyword? (first x))))

(defn- violations
  "What `t` breaks, as keywords."
  [t]
  (cond-> []
    (not (and (block? t) (= :doc (first t))))                     (conj :block/document)
    (not= t (try (edn/read-string {:default tagged-literal} (pr-str t))
                 (catch Exception _ ::unreadable)))                 (conj :block/edn-value)))

;; --- medl-like text -------------------------------------------------------------

(def ^:private fragment
  "Pieces of medl: markers, brackets, shorthands, delimiters and plain words, so
  random sequences hit the parser's edge cases rather than plain prose."
  (gen/one-of
   [(gen/elements ["# " "## " "### " "- " "* " "1. " "3. " "> " ">" "| " " |" "|---|"
                   "[:x" "[:x]" "[:p] " "[:sec #s] " "[:def " "[:h \"a\"]" "[:ref]" "[:ref \"r\"]" ":k: " ":id: " "[@a|pl @b]"
                   "[" "]" "{" "}" "(" ")" "::a" "[::a]" "[:fig::a]" "::" "@fig::a" "@[fig::a]" "#a" "#b" ".f" "{:id :a/b}" "{:id \"s\"}"
                   "@[" "@[a b]" "@[a|pl]|\"x\"" "@[https://x.org]" "@https://x.org/(a)" "@mailto:m@x.org" "[@a \"t\"]" "[[:k 1]]"
                   "{:k 1}" "{:k}" "{x y}" "{}" "'{:a 1}" "@a" "@d/a" "[@a @b]" "|pl" "|\"x\""
                   "`" "``" "$" "$$" "```" "```clj" "*" "**" "_" "__" "~~" "\\" "\\*" "!(" "!(f)"
                   ";;" ";; c" ";" "\"" ":k" ":id" "#inst" "#{1}" "#_" "##Inf"
                   " " "  " "    " "\t" "\n" "\n" "\n" "\n\n" "text" "word" "a" "b"])
    (gen/fmap str gen/char-ascii)]))

(def ^:private medl-text
  (gen/fmap #(apply str %) (gen/vector fragment 0 40)))

;; --- the property ----------------------------------------------------------------

(def ^:private parses-to-a-document
  (prop/for-all [src medl-text]
    (let [t (try (p/parse src) (catch Throwable e e))]
      (and (not (instance? Throwable t)) (empty? (violations t))))))

(defn- env-long [k default]
  (or (some-> (System/getenv k) parse-long) default))

(deftest any-input-gives-a-document
  (let [seed (env-long "MEDL_GEN_SEED" (System/currentTimeMillis))
        r    (tc/quick-check (env-long "MEDL_GEN_TRIALS" 300) parses-to-a-document :seed seed)]
    (is (:pass? r)
        (let [src (-> r :shrunk :smallest first)
              t   (try (p/parse src) (catch Throwable e e))]
          (str "seed " seed ", smallest failing input " (pr-str src) ": "
               (if (instance? Throwable t) (str "threw " (ex-message t)) (str "breaks " (violations t) " in " (pr-str t))))))))
