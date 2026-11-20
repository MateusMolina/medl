;; SPDX-FileCopyrightText: 2026 Mateus Molina
;; SPDX-License-Identifier: Apache-2.0

(ns medl.render-test
  (:require [clojure.test :refer [deftest is testing]]
            [medl.parser :as p]
            [medl.render :as r]
            [clojure.string :as str]))

(deftest built-in-blocks
  (let [html (r/render (p/parse "{:title \"D\"}\n\n## Sec\n{#s}\n\nHi **bold** and @s.\n"))]
    (is (re-find #"<h2><span class=\"secnum\">1</span> Sec</h2>" html))
    (is (re-find #"<strong>bold</strong>" html))
    (is (re-find #"<a class=\"ref\" href=\"#s\">Sec</a>" html) "ref label from section title")))

(deftest open-dispatch
  (testing "an unknown tag renders as a generic environment: content kept, no literal tag"
    (let [html (r/render (p/parse "{:title \"D\"}\n\n[:req {#x} \"keep me\"]\n") {:eval? false})]
      (is (re-find #"keep me" html))
      (is (re-find #"class=\"env env-req\" id=\"x\"" html))
      (is (re-find #"<span class=\"env-kind\">Req 1</span>" html) "kind falls back to the capitalized tag")
      (is (not (re-find #"<req" html)))))
  (testing "an attribute-only block (e.g. an edge) still renders nothing"
    (let [html (r/render (p/parse "{:title \"D\"}\n\n[:satisfy {:from :a :to :b}]\n") {:eval? false})]
      (is (not (re-find #"env-satisfy" html)))))
  (testing "a registered arm specializes the tag without forking core"
    (defmethod r/render-block :req [_ctx _level node]
      (str "<div class=\"req\">" (last node) "</div>"))
    (try
      (let [html (r/render (p/parse "{:title \"D\"}\n\n[:req {#x} \"custom\"]\n") {:eval? false})]
        (is (re-find #"<div class=\"req\">custom</div>" html)))
      (finally (remove-method r/render-block :req)))))

(deftest numbered-ref-label
  (testing "the render-mode numbering flows into the @ref label"
    (let [t   (p/parse "[:render-modes [:theorem {:label \"Theorem\"}]]\n\n[:theorem {#pythag} \"a\"]\n\nsee @pythag.\n")
          html (r/render t {:eval? false})]
      (is (re-find #">Theorem 1</a>" html))))
  (testing "a titled numbered target reads its title; :display selects the number"
    (let [t    (p/parse (str "[:render-modes [:theorem {:label \"Theorem\"}]]\n\n"
                             "[:theorem {#t :title \"Bayes Rule\"} \"a\"]\n\n"
                             "see @t.\n\n[:ref {:display [:label :num]} :t]\n"))
          html (r/render t {:eval? false})]
      (is (re-find #">Bayes Rule</a>" html))
      (is (re-find #">Theorem 1</a>" html)))))

(deftest render-modes
  (let [src  (str "{:title \"D\"}\n\n"
                  "[:render-modes [:thm {:label \"Theorem\"}]]\n\n"
                  "## Sec one\n\n"
                  "[:thm {#t :title \"Bayes\"}]\n    body\n\n"
                  "[:proof {#pr}]\n    steps\n\n"
                  "$$\nE=mc^2\n$$\n{#eq-e}\n\nsee @eq-e.\n")
        html (r/render (p/parse src) {:eval? false})]
    (testing "a [:render-modes] block configures numbering and never renders itself"
      (is (not (re-find #"render-modes" html)))
      (is (re-find #"<span class=\"secnum\">1</span> Sec one" html)))
    (testing "environments carry kind + number + title"
      (is (re-find #"class=\"env env-thm\" id=\"t\"" html))
      (is (re-find #"<span class=\"env-kind\">Theorem 1</span> <span class=\"env-title\">\(Bayes\)</span>" html)))
    (testing "an unnumbered :proof still shows its label"
      (is (re-find #"<span class=\"env-kind\">Proof</span>" html)))
    (testing "an id-carrying equation gets an anchor, a \\tag, and a matching ref label"
      (is (re-find #"class=\"math-block\" id=\"eq-e\"" html))
      (is (re-find #"\\tag\{1\}" html))
      (is (re-find #">Eq. 1</a>" html)))))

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
    (testing "a : attribute selector selects a form or attribute; :plural defaults to +s"
      (is (= ["target"] (go (str (defn* ":title \"reference target\" :short \"target\"") "see @rt:short."))))
      (is (= ["reference targets"]
             (go (str "[:def {:id :rt :title \"reference target\"} \"x\"]\n\nsee @rt:plural.")))))
    (testing "a |word display is a keyword hint; :pl → plural"
      (is (= ["reference targets"]
             (go (str "[:def {:id :rt :title \"reference target\"} \"x\"]\n\nsee @rt|pl."))))
      (is (= ["oxen"]
             (go (str "[:def {:id :ox :title \"ox\" :plural \"oxen\"} \"x\"]\n\nan @ox|pl.")))))
    (testing "a vector :display shows several attributes in order"
      (is (= ["reference target target"]
             (go (str (defn* ":title \"reference target\" :short \"target\"")
                      "[:ref {:display [:title :short]} :rt]")))))
    (testing "an unrecognised keyword hint falls back to the default label"
      (is (= ["Note one"]
             (go "[:note {:id :n1 :title \"Note one\"} \"x\"]\n\nclaim @n1:footnote."))))))

(deftest footnote-render
  (let [src  (str "{:title \"D\"}\n\n[:render-modes]\n\n"
                  "a claim @afoot worth qualifying.\n\n"
                  "[:footnote {#afoot} \"the note body\"]\n")
        html (r/render (p/parse src) {:eval? false})]
    (testing "a plain ref to a numbered footnote renders as a superscript marker"
      (is (re-find #"<sup class=\"footnote-ref\"><a href=\"#afoot\">1</a></sup>" html)))
    (testing "the note is collected into a footnotes list at the end"
      (is (re-find #"<section class=\"footnotes\"><ol><li class=\"footnote\" id=\"afoot\" value=\"1\">the note body</li></ol></section>" html))))
  (testing "an explicit :display opts back into ordinary reference rendering"
    (let [src  (str "{:title \"D\"}\n\n[:render-modes]\n\n"
                    "a claim [@afoot|see the note].\n\n"
                    "[:footnote {#afoot} \"the note body\"]\n")
          html (r/render (p/parse src) {:eval? false})]
      (is (re-find #"<a class=\"ref\" href=\"#afoot\">see the note</a>" html)))))

(deftest def-block-render
  (testing ":def renders the :title as a <dfn>, then its body"
    (let [html (r/render (p/parse "{:title \"D\"}\n\n[:def {#am :title \"attribute map\"}]\n    An EDN map of attributes.\n")
                         {:eval? false})]
      (is (re-find #"<div class=\"def\" id=\"am\"><span class=\"env-kind\">Definition 1</span> <dfn>attribute map</dfn>" html))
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

(deftest comments-hidden-by-default
  ;; @disc010/iss-trailing-comment — `;;` notes are in the tree, not the page
  (let [tree [:doc {} [:p "Body." [:comment "why"]]]]
    (is (not (str/includes? (r/render tree) "why")))
    (is (str/includes? (r/render tree {:show-comments true}) "<span class=\"medl-comment\">why</span>"))))

(deftest content-contract-and-paragraph-children
  ;; @disc010/iss-title-contract and @render/html paragraph children
  (is (str/includes? (r/render (p/parse "[:cite {#c}] A. Censi, 2016.")) "<cite id=\"c\">A. Censi, 2016.</cite>")
      "a title-only block renders its :title")
  (is (str/includes? (r/render [:doc {} [:p "x" [:list [:item "a"]] "y"]])
                     "<p>x</p><ul><li>a</li></ul><p class=\"cont\">y</p>"))
  (is (str/includes? (r/render [:doc {} [:p "a" [:p "b"]]])
                     "<p>a</p><div class=\"p sub\"><p>b</p></div>")))
