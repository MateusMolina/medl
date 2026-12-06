;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.query-test
  "Implementation tests of medl.query's own accessors, which the conformance
  corpus reaches only through the two helpers of the default context."
  (:require [clojure.test :refer [deftest is testing]]
            [medl.parser :as p]
            [medl.query :as q]))

(deftest ids-and-heads
  (let [doc (p/parse "[:def [#token] [#tok]] Token\n    A thing.")
        b   (second doc)]
    (is (= [:token :tok] (q/ids b)))
    (is (= :token (q/id b)))
    (is (= "Token" (q/head-text b)))
    (testing "a namespaced keyword in [:id …] is no id"
      (is (nil? (q/id [:x [:id :a/b]]))))))

(deftest path-of-a-document
  (is (= "a.medl" (q/path [:doc [:path "a.medl"] [:p "x"]])))
  (is (nil? (q/path [:doc [:p "x"]]))))
