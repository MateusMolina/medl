(ns medl.eval-test
  "Implementation tests of medl.eval: what a host may pass, which no
  conformance case reaches (@workflow/impl-test-reach)."
  (:require [clojure.test :refer [deftest is testing]]
            [medl.eval :as e]))

(deftest default-context-runs-pure-core
  (is (= {:ok 3} (e/eval-form (e/context) '(+ 1 2))))
  (testing "splices results into the document"
    (is (= [:doc [:p "n=" 42]]
           (e/eval-doc [:doc [:p "n=" [:eval '(+ 40 2)]]])))))

(deftest sandbox-blocks-io-by-default
  (is (contains? (e/eval-form (e/context) '(slurp "/etc/hostname")) :error)
      "no host/IO access unless the caller grants it")
  (testing "a host may widen the context"
    (is (= {:ok 1} (e/eval-form (e/context {:deny []}) '(do (println "x") 1))))))

(deftest caller-decides-functions-and-result-shape
  (testing "an :eval may return another block, through what its host binds"
    (let [ctx (e/context {:bindings {'row (fn [a b] [:tr [:td a] [:td b]])}})]
      (is (= [:tbody [:tr [:td 1] [:td 2]]]
             (e/eval-doc ctx [:tbody [:eval '(row 1 2)]]))))))
