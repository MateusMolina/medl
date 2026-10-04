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
  (is (= 1 (count (q/blocks tree :req {:where :mandatory})))
      ":where filters by a truthy attribute")
  (is (= :req-ttl (q/id (q/by-id tree :req-ttl))))
  (is (fn? q/blocks))
  (testing "predicate selector"
    (is (= 1 (count (q/blocks tree #(= :satisfy (q/tag %))))))))

(deftest references
  (is (contains? (set (mapcat q/ref-targets (q/blocks tree :p))) :session-token))
  (is (seq (q/refs-to tree :session-token)))
  (testing "dangling: @test-ttl target resolves (there is a :test), :session-token resolves"
    (is (empty? (remove #{} (q/dangling tree)))
        "every same-doc ref in the fixture resolves")))

(deftest dangling-detects-unresolved
  (let [t (p/parse "{:title \"d\"}\n\nsee @nope and @req.\n\n[:req {#req}]\n")]
    (is (= [:nope] (q/dangling t)))))

(deftest graph-edges
  (testing "any block with :from/:to is an edge typed by its tag"
    (let [es (q/edges tree)]
      (is (= 1 (count es)))
      (is (= :satisfy (:type (first es))))
      (is (= {:from :test-ttl :to :req-ttl} (select-keys (first es) [:from :to])))))
  (is (= [:test-ttl] (q/to tree :req-ttl)) "who points at :req-ttl")
  (is (= [:req-ttl] (q/from tree :test-ttl)) "what :test-ttl points to")
  (is (q/edge? tree {:from :test-ttl :to :req-ttl}))
  (is (q/edge? tree {:from :test-ttl :to :req-ttl :type :satisfy}))
  (is (not (q/edge? tree {:from :test-ttl :to :req-ttl :type :rel}))))

(deftest multi-target-and-endpoints
  (testing "multi-target :to fans out"
    (let [t (p/parse "{:title \"d\"}\n\n[:rel {:from @a :to [@x @y]}]\n")]
      (is (= #{{:from :a :to :x} {:from :a :to :y}}
             (set (map #(select-keys % [:from :to]) (q/edges t)))))))
  (testing "per-tag endpoint remap (:act uses :in/:out)"
    (let [t (p/parse "{:title \"d\"}\n\n[:act {:in @creds :out @token}]\n")]
      (is (empty? (q/edges t)) ":act has no :from/:to by default")
      (is (= [{:from :creds :to :token}]
             (map #(select-keys % [:from :to])
                  (q/edges t {:act {:from :in :to :out}})))))))

(deftest unverified-pipeline
  (testing "the motivating case: a mandatory :req that nothing points to"
    (let [unverified (fn [doc]
                       (->> (q/blocks doc :req)
                            (filter (comp :mandatory q/attr))
                            (map q/id)
                            (remove #(seq (q/to doc %)))))]
      ;; :req-ttl is mandatory and satisfied by :test-ttl → verified;
      ;; make an unsatisfied mandatory req to prove the check bites:
      (let [t (p/parse (str "{:title \"d\"}\n\n"
                            "[:req {#a :mandatory true}]\n\n"
                            "[:req {#b :mandatory true}]\n\n"
                            "[:satisfy {:from @tb :to @b}]\n"))]
        (is (= [:a] (unverified t)))))))

(deftest has-class-counts-the-tag
  ;; @disc010/iss-classes — the tag is a class without being in :class
  (let [t (p/parse "[:sec {#a .ref}]\n\n[:sec {#b}]\n\n@a")]
    (is (= [:a] (keep q/id (q/blocks t (q/has-class :ref)))))
    (is (= 1 (count (filter #(= :ref (q/tag %)) (q/blocks t (q/has-class :ref))))) "the inline [:ref :a] too")
    (is (= [:sec :ref] (q/classes (q/by-id t :a))))))
