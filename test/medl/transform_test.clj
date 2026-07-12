;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.transform-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.parser :as p]
            [medl.query :as q]
            [medl.transform :as tr]))

(deftest global-numbering
  (let [t (p/parse "{:title \"D\"}\n\n[:figure {#f1 :src \"a\"}]\n\n[:figure {#f2 :src \"b\"}]\n")
        n (tr/number t {:tag :figure :label "Figure"})
        figs (q/blocks n :figure)]
    (is (= [1 2] (map (comp :num q/attr) figs)) "sequential :num")
    (is (= ["Figure" "Figure"] (map (comp :kind q/attr) figs)) ":kind stamped")))

(deftest preserves-unnumbered-shape
  (let [t (p/parse "{:title \"D\"}\n\nplain para\n\n[:figure {#f :src \"a\"}]\n")
        n (tr/number t {:tag :figure})]
    (is (= [1] (map (comp :num q/attr) (q/blocks n :figure))))
    (testing "a paragraph that was not numbered keeps its original (no added attr map)"
      (let [para (first (q/blocks n :p))]
        (is (nil? (:num (q/attr para))))))))

(deftest scoped-numbering-resets
  (let [src (str "{:title \"D\"}\n\n# A\n{#a}\n\n[:figure {#f1 :src \"x\"}]\n\n"
                 "# B\n{#b}\n\n[:figure {#f2 :src \"y\"}]\n")
        n (tr/number (p/parse src) {:tag :figure :scope :sec})]
    (is (= [1 1] (map (comp :num q/attr) (q/blocks n :figure)))
        "the counter resets under each :sec scope")))
