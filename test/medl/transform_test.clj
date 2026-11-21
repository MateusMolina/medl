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

(deftest unnumbered-blocks-keep-their-shape
  (let [n (tr/apply-modes (p/parse "plain para") {:p {:mode :none}})]
    (is (= [:doc {} [:p "plain para"]] n))))

(deftest footnotes-are-never-prefixed
  (let [n (tr/apply-modes (p/parse "[:footnote {#a} \"x\"]\n\n[:thm {#t} \"y\"]") {:footnote {:mode :counter :prefixed false} :thm {:mode :counter}} {:prefix [3]})]
    (is (= [1] (:num (q/attr (by-id n :a)))))
    (is (= [3 1] (:num (q/attr (by-id n :t)))))))
