;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.relations-test
  "Implementation tests of the relation graph (@workflow/relation-graph,
  @workflow/edge): the edges that `medl.relations/edges` reads from the
  resolved workspace of one document, `a.medl`."
  (:require [clojure.test :refer [deftest is testing]]
            [medl.analyze :as a]
            [medl.parser :as p]
            [medl.relations :as rel]))

(defn- ep
  "The endpoint a case names: `:doc` the document `a.medl`, a keyword its
  block of that id, a vector a chain of ids."
  [x]
  (case x
    :doc ["a.medl"]
    (into ["a.medl"] (if (vector? x) x [x]))))

(defn- edges-of
  "The edges of `src`, written as `a.medl`, as #{[from to type] …} with the
  ends in the notation of `ep`'s results."
  [src]
  (let [doc (into [:doc [:path "a.medl"]] (rest (p/parse src)))
        [d] (a/resolve-workspace [doc])]
    (set (for [{:keys [from to type]} (rel/edges d)] [from to type]))))

(defn- edge [from to type] [(ep from) (ep to) type])

(def ^:private cases
  "[name source #{[from to type] …}]"
  [["satisfy-child"
    "[:inspection [#i] [:satisfy @r1 @r2]]\n[:r [#r1]]\n[:r [#r2]]"
    #{(edge :i :r1 :satisfy) (edge :i :r2 :satisfy)}]
   ["through-a-reference-group"
    "[:inspection [#i] [:satisfy @[r1 r2]]]\n[:r [#r1]]\n[:r [#r2]]"
    #{(edge :i :r1 :satisfy) (edge :i :r2 :satisfy)}]
   ["the-text-a-group-holds-cuts-no-edge"
    "[:test [#t]]\n    @[r1 r2]{both}\n[:r [#r1]]\n[:r [#r2]]"
    #{(edge :t :r1 :p) (edge :t :r2 :p)}]
   ["a-string-beside-a-group-cuts-the-edge"
    "[:test [#t]]\n    see @[r1 r2]\n[:r [#r1]]\n[:r [#r2]]"
    #{}]
   ["a-bracket-of-references-in-a-block-is-data"
    "[:inspection [#i] [:satisfy [@r1 @r2]]]\n[:r [#r1]]\n[:r [#r2]]"
    #{}]
   ["a-block-beside-the-reference-is-no-text"
    "[:test [#t] [:satisfy @r [:author \"m\"]]]\n[:r [#r]]"
    #{(edge :t :r :satisfy)}]
   ["typed-by-the-childs-tag"
    "[:req [#a] [:refines @b] [:see @b]]\n[:req [#b]]"
    #{(edge :a :b :refines) (edge :a :b :see)}]
   ["a-paragraph-that-is-a-reference-alone"
    "[:x [#a]]\n  @r\n[:r [#r]]"
    #{(edge :a :r :p)}]
   ["from-a-nested-block"
    "[:outer [:x [#a] [:rel @r]]]\n[:r [#r]]"
    #{(edge :a :r :rel)}]
   ["to-the-block-of-an-alias"
    "[:x [#a] [#alias] [:rel @r2]]\n[:r [#r] [#r2]]"
    #{(edge :a :r :rel)}]
   ["to-a-document"
    "[:x [#b] [:see @a]]"
    #{(edge :b :doc :see)}]
   ["from-the-document"
    "[#d]\n[:see @r]\n[:r [#r]]"
    #{(edge :doc :r :see)}]
   ["identical-edges-are-one"
    "[:x [#a] [:rel @r] [:rel @r]]\n[:r [#r]]"
    #{(edge :a :r :rel)}]
   ;; the witness of the spec session: one-ended selectors can't tell
   ;; a→c, b→d from a→d, b→c
   ["which-block-links-to-which"
    "[:x [#a] [:rel @c]]\n[:x [#b] [:rel @d]]\n[:y [#c]]\n[:y [#d]]"
    #{(edge :a :c :rel) (edge :b :d :rel)}]
   ["text-beside-the-reference"
    "[:x [#a] [:p \"see \" @b]]\n[:b [#b]]"
    #{}]
   ["a-reference-child-of-the-block-itself"
    "[:p [#x] \"see \" @a]\n[:a [#a]]"
    #{}]
   ["a-head-links-nothing"
    "[:def [#x]] @y\n[:y [#y]]"
    #{}]
   ["no-id-to-link-from"
    "[:satisfy @r]\n[:r [#r]]"
    #{}]
   ["unresolved-links-nothing"
    "[:x [#a] [:rel @nowhere]]"
    #{}]
   ["a-reference-group-child-links-nothing"
    "[:x [#x] @[a b]]\n[:a [#a]]\n[:b [#b]]"
    #{}]
   ["a-group-in-running-text"
    "see @[a b]. [#x]\n\n[:a [#a]]\n[:b [#b]]"
    #{}]
   ["a-reference-in-data-links-nothing"
    "[:x [#a] [:rel {:k @r}]]\n[:r [#r]]"
    #{}]
   ["a-keyword-links-nothing"
    "[:x [#a] [:rel :r]]\n[:r [#r]]"
    #{}]
   ["references-in-prose-link-nothing"
    "See @a and @[b c].\n\n[:a [#a]]"
    #{}]
   ["from-blocks-sharing-an-id-in-two-scopes"
    "[:fig [#f1] [:comp [#c] [:satisfy @r]]]\n[:fig [#f2] [:comp [#c] [:satisfy @r]]]\n[:req [#r]]"
    #{(edge [:f1 :c] :r :satisfy) (edge [:f2 :c] :r :satisfy)}]])

(deftest edges
  (doseq [[nm src expected] cases]
    (testing nm
      (is (= expected (edges-of src))))))
