;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.query-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.parser :as p]
            [medl.query :as q]))

(def tree
  (p/parse (str "{:title \"auth\"}\n\n"
                "## Session token\n{#session-token}\n\n"
                "A note about @session-token.\n\n"
                "[:req {#req-ttl :mandatory true} \"expires\"]\n\n"
                "[:req {#req-idle} \"idle\"]\n\n"
                "[:satisfy {:from @test-ttl :to @req-ttl}]\n\n"
                "[:test {#test-ttl} \"checks ttl\"]\n")))

(deftest blocks-and-selection
  (is (= 2 (count (q/blocks tree :req))))
  (is (fn? q/blocks))
  (testing "predicate selector"
    (is (= 1 (count (q/blocks tree #(= :satisfy (q/tag %))))))))

(deftest graph-edges
  (testing "any block with :from/:to is an edge typed by its tag"
    (let [es (q/edges tree)]
      (is (= 1 (count es)))
      (is (= :satisfy (:type (first es))))
      (is (= {:from :test-ttl :to :req-ttl} (select-keys (first es) [:from :to]))))))

(deftest multi-target
  (testing "multi-target :to fans out"
    (let [t (p/parse "{:title \"d\"}\n\n[:rel {:from @a :to [@x @y]}]\n")]
      (is (= #{{:from :a :to :x} {:from :a :to :y}}
             (set (map #(select-keys % [:from :to]) (q/edges t))))))))

(deftest has-class-counts-the-tag
  ;; @disc010/iss-classes — the tag is a class without being in :class
  (let [t (p/parse "[:sec {#a .ref}]\n\n[:sec {#b}]\n\n@a")]
    (is (= [:a] (keep q/id (q/blocks t (q/has-class :ref)))))
    (is (= 1 (count (filter #(= :ref (q/tag %)) (q/blocks t (q/has-class :ref))))) "the inline [:ref :a] too")
    (is (= [:sec :ref] (q/classes (first (q/blocks t #(= :a (q/id %)))))))))
