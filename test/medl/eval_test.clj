(ns medl.eval-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.java.shell]
            [clojure.string]
            [medl.eval :as e]))

(deftest default-context-runs-pure-core
  (is (= {:ok 3} (e/eval-form (e/context) '(+ 1 2))))
  (testing "splices results into the tree"
    (is (= [:doc {} [:p "n=" 42]]
           (e/eval-tree [:doc {} [:p "n=" [:eval '(+ 40 2)]]])))))

(deftest sandbox-blocks-io-by-default
  (is (contains? (e/eval-form (e/context) '(slurp "/etc/hostname")) :error)
      "no host/IO access unless the caller grants it")
  (testing "a host may widen the context"
    (is (= {:ok 1} (e/eval-form (e/context {:deny []}) '(do (println "x") 1))))))

(deftest caller-decides-functions-and-result-shape
  (testing "an :eval may return another block — the evaluator's choice"
    (let [ctx (e/context {:bindings {'row (fn [a b] [:tr [:td a] [:td b]])}})]
      (is (= [:tbody [:tr [:td 1] [:td 2]]]
             (e/eval-tree ctx [:tbody [:eval '(row 1 2)]]))))))

(deftest cell-eval-keeps-source-and-splices-result
  (testing "an :eval with an :id keeps its source and gains a sibling :result"
    (is (= [:doc {}
            [:eval {:id :x} '(+ 1 2)]
            [:result {:for :x} 3]]
           (e/eval-tree [:doc {} [:eval {:id :x} '(+ 1 2)]]))))
  (testing "a stale :result is refreshed, not duplicated"
    (is (= [:doc {}
            [:eval {:id :x} '(+ 1 2)]
            [:result {:for :x} 3]]
           (e/eval-tree [:doc {}
                         [:eval {:id :x} '(+ 1 2)]
                         [:result {:for :x} 999]]))))
  (testing "replace-mode (no :id) still substitutes the node"
    (is (= [:doc {} 3] (e/eval-tree [:doc {} [:eval '(+ 1 2)]])))))

(deftest errors-become-nodes
  (testing "a failed form gives an error block whose source is the form (@eval/eval-error)"
    (let [[tag attrs src] (second (e/eval-tree [:p [:eval '(nope)]]))]
      (is (= :error tag))
      (is (string? (:message attrs)))
      (is (= "(nope)" src)))))

(deftest renders-through-the-cli-task
  (testing "bb medl render evaluates with doc bound, inside a bb task as at a REPL"
    (let [dir (.toFile (java.nio.file.Files/createTempDirectory "medl-eval" (make-array java.nio.file.attribute.FileAttribute 0)))
          in  (java.io.File. dir "d.medl")
          out (java.io.File. dir "d.html")]
      (spit in "x !(str \"first-\" (name (first doc)))\n\n!(do (def y 1) 1) and !(identity y)\n")
      (let [{:keys [exit]} (clojure.java.shell/sh "bb" "medl" "render" (.getPath in) "-o" (.getPath out))
            html (slurp out)]
        (is (zero? exit))
        (is (clojure.string/includes? html "first-doc"))
        (is (clojure.string/includes? html "Unable to resolve symbol: y") "forms are isolated")))))
