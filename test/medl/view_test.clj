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
    (is (= [:row {:header true} [:cell "id"] [:cell "mandatory"]] (nth tbl 1)))
    (is (= [:row [:cell "a"] [:cell "true"]] (nth tbl 2)))
    (is (= [:row [:cell "b"] [:cell ""]] (nth tbl 3)) "missing attr ⇒ blank cell")))

(deftest matrix-view
  (let [reqs  (q/blocks doc :req)
        tests (q/blocks doc :test)
        m (v/matrix reqs tests
                    (fn [r t] (when (q/edge? doc {:from (q/id t) :to (q/id r)}) "x")))]
    (is (= :table (first m)))
    (is (= [:row {:header true} [:cell ""] [:cell "t1"]] (nth m 1)) "corner blank + col headers")
    ;; row :a is satisfied by test :t1 → "x"; row :b is not → blank
    (is (= [:row [:cell "a"] [:cell "x"]] (nth m 2)))
    (is (= [:row [:cell "b"] [:cell ""]] (nth m 3)))))

(deftest list-view
  (is (= [:list [:item "a"] [:item "b"]] (v/list (q/blocks doc :req)))))
