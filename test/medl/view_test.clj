;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.view-test
  (:require [clojure.test :refer [deftest is]]
            [medl.parser :as p]
            [medl.query :as q]
            [medl.view :as v]))

(def doc
  (p/parse (str "{:title \"D\"}\n\n"
                "[:req {#a :mandatory true} \"x\"]\n\n"
                "[:req {#b} \"y\"]\n\n"
                "[:test {#t1} \"checks a\"]\n\n"
                "[:satisfy {:from @t1 :to @a}]\n")))

(deftest table-view
  (let [tbl (v/table (q/blocks doc :req) [:id :mandatory])]
    (is (= :table (first tbl)))
    (is (= [:tr [:th "id"] [:th "mandatory"]] (-> tbl (nth 1) second)))
    (is (= [:tr [:td "a"] [:td "true"]] (-> tbl (nth 2) (nth 1))))
    (is (= [:tr [:td "b"] [:td ""]] (-> tbl (nth 2) (nth 2))) "missing attr ⇒ blank cell")))

(deftest matrix-view
  (let [reqs  (q/blocks doc :req)
        tests (q/blocks doc :test)
        m (v/matrix reqs tests
                    (fn [r t] (when (q/edge? doc {:from (q/id t) :to (q/id r)}) "x")))]
    (is (= :table (first m)))
    (is (= [:tr [:th ""] [:th "t1"]] (-> m (nth 1) second)) "corner blank + col headers")
    ;; row :a is satisfied by test :t1 → "x"; row :b is not → blank
    (is (= [:tr [:th "a"] [:td "x"]] (-> m (nth 2) (nth 1))))
    (is (= [:tr [:th "b"] [:td ""]] (-> m (nth 2) (nth 2))))))

(deftest list-view
  (is (= [:ul [:li "a"] [:li "b"]] (v/list (q/blocks doc :req)))))
