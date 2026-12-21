(ns medl.ci-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.ci :as ci]))

(deftest new-violations-leave-out-open-work-and-what-the-base-had
  (let [orphan  {:req :trace-orphan :id :t1 :where :index/t1 :severity :error}
        dup     {:req :req-id :id :d1/x :where :d1/x :severity :error}
        open    {:req :state-complete :id :d1/r :where :d1/r :severity :error}
        uncov   {:req :trace-covered :id :d1/r :where :d1/r :severity :error}
        stale   {:req :trace-inspection-current :id :i :where :inspections/i :severity :error}]
    (testing "a violation the merge adds is reported"
      (is (= [orphan] (ci/new-violations [] [orphan]))))
    (testing "one the base already had is not"
      (is (= [] (ci/new-violations [dup] [dup]))))
    (testing "open work is never reported"
      (is (= [] (ci/new-violations [] [open uncov stale]))))
    (testing "only the new one of several"
      (is (= [orphan] (ci/new-violations [dup open] [dup open orphan]))))))
