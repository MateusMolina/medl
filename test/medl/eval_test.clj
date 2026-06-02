(ns medl.eval-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.eval :as e]))

(deftest default-context-runs-pure-core
  (is (= {:ok 3} (e/eval-form (e/context) '(+ 1 2))))
  (testing "splices results into the tree"
    (is (= [:doc {} [:p "n=" 42]]
           (e/eval-tree [:doc {} [:p "n=" [:eval '(+ 40 2)]]])))))

(deftest sandbox-blocks-io-by-default
  (is (contains? (e/eval-form (e/context) '(slurp "/etc/hostname")) :error)
      "no host/IO access unless the caller grants it"))

(deftest caller-decides-functions-and-result-shape
  (testing "an :eval may return another block — the evaluator's choice"
    (let [ctx (e/context {:bindings {'row (fn [a b] [:tr [:td a] [:td b]])}})]
      (is (= [:tbody [:tr [:td 1] [:td 2]]]
             (e/eval-tree ctx [:tbody [:eval '(row 1 2)]]))))))

(deftest errors-become-nodes
  (let [[tag err] (second (e/eval-tree [:p [:eval '(nope)]]))]
    (is (= :eval-error tag))
    (is (= '(nope) (:form err)))
    (is (string? (:message err))))
  (testing "custom :on-error mapping"
    (is (= [:p "?"]
           (e/eval-tree (e/context) [:p [:eval '(nope)]] {:on-error (constantly "?")})))))
