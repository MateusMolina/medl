(ns medl.parser-test
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [medl.parser :as p]))

(defn- inlines [s] (p/inline-parse s))

(deftest inline-formatting
  (is (= [[:b "bold"]] (inlines "**bold**")))
  (is (= [[:i "italic"]] (inlines "*italic*")))
  (is (= [[:s "struck"]] (inlines "~~struck~~")))
  (is (= [[:code ":id"]] (inlines "`:id`")))
  (is (= [[:code {:lang :math} "e = mc^2"]] (inlines "$e = mc^2$")))
  (is (= ["a " [:b "b"] " c " [:i "d"] "."] (inlines "a **b** c *d*.")))
  (is (= [[:code "**x**"]] (inlines "`**x**`"))
      "markup inside inline code stays literal"))

(deftest inline-links
  (is (= [[:link {:href "https://clojure.org"} "external link"]]
         (inlines "[external link](https://clojure.org)")))
  (is (= ["see " [:link {:href "u"} "here"] "."] (inlines "see [here](u)."))))

(deftest references
  (is (= [[:ref :id]] (inlines "[[id]]")))
  (is (= [[:ref :file/id]] (inlines "[[file/id]]")))
  (is (= [[:ref [:a :b :c]]] (inlines "[[a b c]]"))
      "several space-separated targets become a vector")
  (is (= [[:ref {:display "alias text"} :id]] (inlines "[[id|alias text]]"))
      "a string after | is an alias")
  (is (= [[:ref {:display :plural} :id]] (inlines "[[id|:plural]]"))
      "a keyword after | is a presentation hint")
  (is (= [[:ref [:about :proposal]]] (inlines "[[about proposal]]"))))

(deftest eval-shorthand
  (is (= [[:eval '(inc 1)]] (inlines "!(inc 1)")))
  (is (= ["x " [:eval '(+ 1 2)] " y"] (inlines "x !(+ 1 2) y"))))

(deftest paragraphs-blank-line-separated
  (testing "single line breaks join, blank lines split (LaTeX-style)"
    (is (= [:doc {}
            [:p "This is. In the same paragraph."]
            [:p "This is another paragraph."]]
           (p/parse "This is.\nIn the same paragraph.\n\nThis is another paragraph.")))))

(deftest headings-nest-into-sections
  (is (= [:doc {}
          [:sec {:id :a :title "A"}
           [:p "x"]
           [:sec {:title "B"} [:p "y"]]]]
         (p/parse "# A\n{:id :a}\n\nx\n\n## B\n\ny"))))

(deftest tables
  (is (= [:doc {}
          [:table {:id :t}
           [:thead [:tr [:th "h1"] [:th "h2"]]]
           [:tbody [:tr [:td [:code "a"]] [:td "b"]]]]]
         (p/parse "| h1 | h2 |\n|----|----|\n| `a` | b |\n{:id :t}"))))

(deftest literal-edn-passes-through
  (is (= [:doc {} [:figure {:id :f :src "p" :alt "a"} "cap " [:code ".x"]]]
         (p/parse "[:figure {:id :f :src \"p\" :alt \"a\"}\n \"cap \" [:code \".x\"]]"))))

(deftest golden-proposal
  (testing "parsing spec/proposal.md reproduces spec/proposal.clj"
    (let [actual   (p/parse (slurp "spec/proposal.md"))
          expected (edn/read-string (slurp "spec/proposal.clj"))]
      (is (= (p/normalize expected) (p/normalize actual))))))
