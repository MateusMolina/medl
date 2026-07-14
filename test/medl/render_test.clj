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

(deftest ref-display-rules
  (let [defn* (fn [attrs] (str "[:def {:id :rt " attrs "} \"a block that acts as a definition\"]\n\n"))
        go    (fn [src] (map second (re-seq #"<a class=\"ref\"[^>]*>([^<]*)</a>"
                                            (r/render (p/parse (str "{:title \"D\"}\n\n" src)) {:eval? false}))))]
    (testing "no :short — the label is the target's :title, every time"
      (is (= ["attribute map" "attribute map"]
             (go (str "[:def {:id :am :title \"attribute map\"} \"x\"]\n\n@am and @am.")))))
    (testing ":short — first mention full (:full), later mentions :short"
      (is (= ["the reference target" "target" "target"]
             (go (str (defn* ":title \"reference target\" :short \"target\" :full \"the reference target\"")
                      "@rt then @rt and @rt.")))))
    (testing ":short with no :full — first mention is \"base (short)\""
      (is (= ["reference target (target)" "target"]
             (go (str (defn* ":title \"reference target\" :short \"target\"")
                      "@rt then @rt.")))))
    (testing "a keyword :display selects a form or attribute; :plural defaults to +s"
      (is (= ["target"] (go (str (defn* ":title \"reference target\" :short \"target\"") "see @rt|:short."))))
      (is (= ["reference targets"]
             (go (str "[:def {:id :rt :title \"reference target\"} \"x\"]\n\nsee @rt|:plural.")))))
    (testing "a vector :display shows several attributes in order"
      (is (= ["reference target target"]
             (go (str (defn* ":title \"reference target\" :short \"target\"")
                      "[:ref {:display [:title :short]} :rt]")))))
    (testing "an unrecognised keyword hint falls back to the default label"
      (is (= ["Note one"]
             (go "[:note {:id :n1 :title \"Note one\"} \"x\"]\n\nclaim @n1|:footnote."))))))

(deftest def-block-render
  (testing ":def renders the :title as a <dfn>, then its body"
    (let [html (r/render (p/parse "{:title \"D\"}\n\n[:def {#am :title \"attribute map\"}]\n    An EDN map of attributes.\n")
                         {:eval? false})]
      (is (re-find #"<div class=\"def\" id=\"am\"><dfn>attribute map</dfn>" html))
      (is (re-find #"An EDN map of attributes" html)))))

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
