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

(deftest shared-counter-with-prefix
  (testing "a tag set shares one counter; :labels keeps each tag's own :kind; :prefix roots the numbers"
    (let [t (p/parse "{:title \"D\"}\n\n[:thm {#t1} \"a\"]\n\n[:prop {#p1} \"b\"]\n\n[:thm {#t2} \"c\"]\n")
          n (tr/number t {:tag #{:thm :prop}
                          :labels {:thm "Theorem" :prop "Proposition"}
                          :prefix "3."})
          envs (q/blocks n #(#{:thm :prop} (q/tag %)))]
      (is (= ["3.1" "3.2" "3.3"] (map (comp :num q/attr) envs)))
      (is (= ["Theorem" "Proposition" "Theorem"] (map (comp :kind q/attr) envs))))))

(deftest hierarchical-numbering
  (let [src "{:title \"D\"}\n\n# A\n\n## A1\n\n## A2\n\n# B\n"
        n   (tr/number-hierarchical (p/parse src) {:tag :sec :prefix 2})]
    (is (= ["2.1" "2.1.1" "2.1.2" "2.2"]
           (map (comp :num q/attr) (q/blocks n :sec)))
        "dotted sibling numbers, rooted at the prefix")))

(deftest render-modes
  (let [src (str "{:title \"D\"}\n\n# A\n\n"
                 "[:thm {#t :title \"T\"}]\n    body\n\n"
                 "[:zzz {#z}]\n    custom\n\n"
                 "[:proof {#pr}]\n    steps\n\n"
                 "$$\nE=mc^2\n$$\n{#eq-e}\n\n$$\nanon\n$$\n")
        n   (tr/apply-modes (p/parse src) tr/default-modes {:prefix 4})]
    (testing ":sec is hierarchical, rooted at the prefix"
      (is (= ["4.1"] (map (comp :num q/attr) (q/blocks n :sec)))))
    (testing "a known environment and an unheard-of custom tag both count"
      (is (= "4.1" (:num (q/attr (q/by-id n :t)))))
      (is (= "Theorem" (:kind (q/attr (q/by-id n :t)))))
      (is (= "4.1" (:num (q/attr (q/by-id n :z)))) "the :* fallback numbers :zzz")
      (is (= "Zzz" (:kind (q/attr (q/by-id n :z))))))
    (testing ":none tags stay unnumbered"
      (is (nil? (:num (q/attr (q/by-id n :pr))))))
    (testing "only id-carrying equations are numbered (the :eq pseudo-tag)"
      (is (= "4.1" (:num (q/attr (q/by-id n :eq-e)))))
      (is (= "Eq." (:kind (q/attr (q/by-id n :eq-e)))))
      (is (= 1 (count (filter (comp :num q/attr) (q/blocks n :code-block))))))))

(deftest footnote-mode
  (let [src (str "{:title \"D\"}\n\n# A\n\nclaim @afoot and @bfoot.\n\n"
                 "[:footnote {#afoot} \"first note\"]\n\n"
                 "more prose\n\n"
                 "[:footnote {#bfoot} \"second note\"]\n")
        n   (tr/apply-modes (p/parse src) tr/default-modes {:prefix 3})]
    (testing "flat, never-prefixed numbering even under a chapter prefix"
      (is (= [1 2] (map (comp :num q/attr) (q/blocks n :footnote)))))
    (testing "the blocks are relocated into one [:footnotes] group at the tree end"
      (let [tail (last n)]
        (is (= :footnotes (q/tag tail)))
        (is (= [:afoot :bfoot] (map q/id (q/children tail)))))
      (is (empty? (->> (q/blocks n :sec) (mapcat #(q/blocks % :footnote))))
          "no footnote remains in the prose flow"))
    (testing "footnote-tags reads the mode map"
      (is (= #{:footnote} (tr/footnote-tags tr/default-modes))))))

(deftest doc-modes-config
  (let [src (str "{:title \"D\"}\n\n"
                 "[:render-modes [:thm {:label \"Satz\"}] [:prop {:counter :thm}]]\n\n"
                 "[:thm {#t1} \"a\"]\n\n[:prop {#p1} \"b\"]\n")
        cfg (tr/doc-modes (p/parse src))
        n   (tr/apply-modes (p/parse src)
                            (merge-with merge tr/default-modes cfg)
                            {:prefix 1})]
    (is (= {:thm {:label "Satz"} :prop {:counter :thm}} cfg))
    (is (= "Satz" (:kind (q/attr (q/by-id n :t1)))) "the doc's label overrides")
    (is (= ["1.1" "1.2"] [(:num (q/attr (q/by-id n :t1))) (:num (q/attr (q/by-id n :p1)))])
        ":counter :thm shares the theorem counter")))
