;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.render-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.parser :as p]
            [medl.render :as r]))

(deftest built-in-blocks
  (let [html (r/render (p/parse "{:title \"D\"}\n\n# Sec\n{#s}\n\nHi **bold** and @s.\n"))]
    (is (re-find #"<h2>Sec</h2>" html))
    (is (re-find #"<strong>bold</strong>" html))
    (is (re-find #"<a class=\"ref\" href=\"#s\">Sec</a>" html) "ref label from section title")))

(deftest open-dispatch
  (testing "an unknown tag falls back to emitting its children"
    (let [html (r/render (p/parse "{:title \"D\"}\n\n[:req {#x} \"keep me\"]\n") {:eval? false})]
      (is (re-find #"keep me" html))
      (is (not (re-find #"<req" html)))))
  (testing "a registered arm specializes the tag without forking core"
    (defmethod r/render-block :req [_ctx _level node]
      (str "<div class=\"req\">" (last node) "</div>"))
    (try
      (let [html (r/render (p/parse "{:title \"D\"}\n\n[:req {#x} \"custom\"]\n") {:eval? false})]
        (is (re-find #"<div class=\"req\">custom</div>" html)))
      (finally (remove-method r/render-block :req)))))

(deftest numbered-ref-label
  (testing "medl.transform numbering flows into the @ref label"
    (let [t   (p/parse "{:title \"D\"}\n\n[:theorem {#pythag} \"a\"]\n\nsee @pythag.\n")
          num (medl.transform/number t {:tag :theorem :label "Theorem"})
          html (r/render num {:eval? false})]
      (is (re-find #">Theorem 1</a>" html)))))

(deftest in-document-query-splice
  (testing "an :eval cell queries the doc (bound as `doc`) and splices a table"
    (let [src (str "{:title \"D\"}\n\n"
                   "[:req {#a :mandatory true} \"x\"]\n\n"
                   "[:req {#b} \"y\"]\n\n"
                   "[:eval {:id :idx} (view/table (q/blocks doc :req) [:id])]\n")
          html (r/render (p/parse src))]
      (is (re-find #"<table" html) "a table was generated and rendered")
      (is (re-find #"<td>a</td>" html))
      (is (re-find #"<td>b</td>" html)))))
