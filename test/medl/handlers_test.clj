;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.handlers-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.parser :as p]
            [medl.query :as q]
            [medl.render :as r]
            [medl.handlers :as h]))

(deftest replace-mode
  (testing "a ```mermaid block with no :id is replaced by its diagram result"
    (let [t (p/parse "{:title \"D\"}\n\n```mermaid\nflowchart LR\n  A --> B\n```\n")
          out (h/apply-handlers t)
          diag (first (q/blocks out :diagram))]
      (is (nil? (seq (q/blocks out :code-block))) "source block is consumed")
      (is (= :mermaid (:kind (q/attr diag))))
      (is (= "flowchart LR\n  A --> B" (first (q/children diag)))))))

(deftest cell-mode
  (testing "a ```mermaid {#id} block keeps its source and gains a :result sibling"
    (let [t (p/parse "{:title \"D\"}\n\n```mermaid {#arch}\nflowchart LR\n  A --> B\n```\n")
          out (h/apply-handlers t)]
      (is (seq (q/blocks out :code-block)) "source is kept")
      (let [res (first (q/blocks out :result))]
        (is (= :arch (:for (q/attr res))))
        (is (= :diagram (q/tag (first (q/children res)))))))))

(deftest refresh-stale-result
  (testing "re-running replaces a stale :result rather than appending"
    (let [t   (p/parse "{:title \"D\"}\n\n```mermaid {#arch}\nA --> B\n```\n")
          one (h/apply-handlers t)
          two (h/apply-handlers one)]
      (is (= 1 (count (q/blocks two :result))) "exactly one result after two passes"))))

(deftest unhandled-language-untouched
  (testing "a language with no handler passes through unchanged"
    (let [t (p/parse "{:title \"D\"}\n\n```clojure\n(inc 1)\n```\n")]
      (is (= t (h/apply-handlers t))))))

(deftest extensible
  (testing "a user can register a new language handler"
    (defmethod h/handle :dot [block] [:diagram {:kind :dot} (apply str (q/children block))])
    (try
      (let [t   (p/parse "{:title \"D\"}\n\n```dot\ndigraph{a->b}\n```\n")
            out (h/apply-handlers t)]
        (is (= :dot (:kind (q/attr (first (q/blocks out :diagram)))))))
      (finally (remove-method h/handle :dot)))))

(deftest render-mermaid-html
  (testing "mermaid renders to a client-side container and injects the runtime once"
    (let [html (r/render (p/parse "{:title \"D\"}\n\n```mermaid\nflowchart LR\n  A --> B\n```\n")
                         {:eval? false})]
      (is (re-find #"<pre class=\"mermaid\">flowchart LR" html))
      (is (re-find #"mermaid@11" html) "runtime script injected when a diagram is present")))
  (testing "no mermaid ⇒ no runtime script"
    (let [html (r/render (p/parse "{:title \"D\"}\n\nplain.\n") {:eval? false})]
      (is (not (re-find #"mermaid@11" html))))))
