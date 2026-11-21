;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.transform-test
  "Implementation tests of medl.transform; the render-mode pass itself is
  specified by @render/modes and checked by the conformance corpus."
  (:require [clojure.test :refer [deftest is testing]]
            [medl.parser :as p]
            [medl.query :as q]
            [medl.transform :as tr]))

(defn- by-id [tree id] (first (q/blocks tree #(= id (q/id %)))))

(deftest default-modes
  (let [src (str "## A\n\n"
                 "[:thm {#t :title \"T\"}]\n    body\n\n"
                 "[:zzz {#z}]\n    custom\n\n"
                 "[:proof {#pr}]\n    steps\n\n"
                 "$$\nE=mc^2\n$$\n{#eq-e}\n\n$$\nanon\n$$\n")
        n   (tr/apply-modes (p/parse src) tr/default-modes)]
    (testing "a known environment and an unheard-of custom tag both count"
      (is (= {:num [1] :label "Theorem"} (select-keys (q/attr (by-id n :t)) [:num :label])))
      (is (= [1] (:num (q/attr (by-id n :z)))) "the :* fallback numbers :zzz"))
    (testing ":proof is :none, labelled"
      (is (= {:label "Proof"} (select-keys (q/attr (by-id n :pr)) [:num :label]))))
    (testing "only id-carrying equations are numbered (the :eq pseudo-tag)"
      (is (= [1] (:num (q/attr (by-id n :eq-e)))))
      (is (= 1 (count (filter (comp :num q/attr) (q/blocks n :code-block))))))))

(deftest unnumbered-blocks-keep-their-shape
  (let [n (tr/apply-modes (p/parse "plain para") tr/default-modes)]
    (is (= [:doc {} [:p "plain para"]] n))))

(deftest footnotes-are-never-prefixed
  (let [n (tr/apply-modes (p/parse "[:footnote {#a} \"x\"]\n\n[:thm {#t} \"y\"]") tr/default-modes {:prefix [3]})]
    (is (= [1] (:num (q/attr (by-id n :a)))))
    (is (= [3 1] (:num (q/attr (by-id n :t)))))))
