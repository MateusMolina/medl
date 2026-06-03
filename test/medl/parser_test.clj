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
  (is (= [[:ref :id]] (inlines "[[:id]]")))
  (is (= [[:ref :file/id]] (inlines "[[:file/id]]")))
  (is (= [[:ref [:a :b :c]]] (inlines "[[:a :b :c]]"))
      "several space-separated targets become a vector")
  (is (= [[:ref {:display "alias text"} :id]] (inlines "[[:id|alias text]]"))
      "a string after | is an alias")
  (is (= [[:ref {:display :plural} :id]] (inlines "[[:id|:plural]]"))
      "a keyword after | is a presentation hint")
  (is (= [[:ref [:about :proposal]]] (inlines "[[:about :proposal]]")))
  (is (= [[:ref :id]] (inlines "[[id]]"))
      "a bare (un-prefixed) target is still accepted leniently"))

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

(deftest task-checkboxes
  (testing "`- [ ]` and `- [x]` compile to :task blocks with :status"
    (is (= [:doc {}
            [:ul
             [:task {:status :open} "open one"]
             [:task {:status :closed} "done one"]]]
           (p/parse "- [ ] open one\n- [x] done one"))))
  (testing "the x is case-insensitive"
    (is (= [:doc {} [:ul [:task {:status :closed} "done"]]]
           (p/parse "- [X] done"))))
  (testing "a plain bullet is still a :li"
    (is (= [:doc {} [:ul [:li "plain"]]]
           (p/parse "- plain"))))
  (testing "refs inside a task are parsed as inlines"
    (is (= [:doc {} [:ul [:task {:status :open} "see " [:ref :x]]]]
           (p/parse "- [ ] see [[x]]")))))

(deftest inline-attribute-maps
  (testing "a {...} adjacent to an inline block attaches as its attributes"
    (is (= [[:b {:id :bold-text} "paragraph"]] (inlines "**paragraph** {:id :bold-text}")))
    (is (= [[:code {:lang :java} "code()"]] (inlines "`code()` {:lang :java}")))
    (is (= ["x " [:ref {:class :nav} :a] " y"] (inlines "x [[:a]] {:class :nav} y"))))
  (testing "the {...} is merged into an existing attribute map"
    (is (= [[:code {:lang :math :id :e} "e=mc^2"]] (inlines "$e=mc^2$ {:id :e}"))))
  (testing "a {...} not adjacent to a block stays literal text"
    (is (= ["just {a b} text"] (inlines "just {a b} text"))))
  (testing "an invalid map after a block is left as text"
    (is (= [[:b "x"] " {not a map"] (inlines "**x** {not a map")))))

(deftest block-attribute-maps
  (testing "a {...} line after a paragraph attaches to the paragraph"
    (is (= [:doc {} [:p {:id :a-par} "hello " [:b "world"]]]
           (p/parse "hello **world**\n{:id :a-par}"))))
  (testing "the user's worked example from the spec"
    (is (= [:doc {}
            [:p {:id :a-par}
             "This is a " [:b {:id :bold-text} "paragraph"] " and this is a "
             [:code {:lang :java} "code()"] "."]
            [:p [:ref :a-par] " has " [:ref :bold-text]
             " and a java code block that is not referentiable."]]
           (p/parse (str "This is a **paragraph** {:id :bold-text} and this is a `code()` {:lang :java}.\n"
                         "{:id :a-par}\n\n"
                         "[[:a-par]] has [[:bold-text]] and a java code block that is not referentiable."))))))

(deftest semicolon-comments
  (testing "`;;` at line start is a medl comment, dropped from the tree"
    (is (= [:doc {} [:p "before"] [:p "after"]]
           (p/parse "before\n;; this is a comment\nafter"))))
  (testing "a single `;` in prose is literal text, not a comment"
    (is (= [:doc {} [:p "see here; then there"]]
           (p/parse "see here; then there"))))
  (testing "a comment line between paragraphs does not merge them"
    (is (= [:doc {} [:p "one"] [:p "two"]]
           (p/parse "one\n\n;; note\n\ntwo")))))

(deftest display-math-blocks
  (testing "single-line $$ … $$ is a math code-block"
    (is (= [:doc {} [:code-block {:lang :math} "x^2 = y"]]
           (p/parse "$$ x^2 = y $$"))))
  (testing "multi-line $$ block scans to the closing $$ line (disc002 issue 3)"
    (is (= [:doc {} [:code-block {:lang :math} "d_{\\max} = \\max_s d(s)"]]
           (p/parse "$$\nd_{\\max} = \\max_s d(s)\n$$"))))
  (testing "a multi-line $$ block does not crash and prose after it is a sibling"
    (is (= [:doc {}
            [:code-block {:lang :math} "a + b"]
            [:p "after the block."]]
           (p/parse "$$\na + b\n$$\n\nafter the block.")))))

(deftest literal-edn-passes-through
  (is (= [:doc {} [:figure {:id :f :src "p" :alt "a"} "cap " [:code ".x"]]]
         (p/parse "[:figure {:id :f :src \"p\" :alt \"a\"}\n \"cap \" [:code \".x\"]]"))))

(deftest indentation-as-block-content
  (testing "indented text after a block opener becomes its (paragraph) children"
    (is (= [:doc {}
            [:activity {:id :a} [:p "This belongs to the activity."]]]
           (p/parse "[:activity {:id :a}]\n    This belongs to the activity."))))
  (testing "a less-indented line is a sibling, not a child"
    (is (= [:doc {}
            [:activity {:id :a} [:p "child"]]
            [:p "sibling"]]
           (p/parse "[:activity {:id :a}]\n    child\nsibling"))))
  (testing "nesting: a deeper block opener nests under the shallower one"
    (is (= [:doc {}
            [:activity {:id :a}
             [:p "owned by activity"]
             [:generic {:id :b} [:p "owned by generic"]]]]
           (p/parse (str "[:activity {:id :a}]\n"
                         "    owned by activity\n"
                         "    [:generic {:id :b}]\n"
                         "        owned by generic")))))
  (testing "blank lines do not close a block"
    (is (= [:doc {}
            [:activity {:id :a} [:p "first"] [:p "second"]]]
           (p/parse "[:activity {:id :a}]\n    first\n\n    second"))))
  (testing "tabs are normalized so a tab-indented child still attaches"
    (is (= [:doc {} [:activity {:id :a} [:p "tabbed child"]]]
           (p/parse "[:activity {:id :a}]\n\ttabbed child")))))

(deftest golden-proposal
  (testing "parsing spec/proposal.medl reproduces spec/proposal.clj"
    (let [actual   (p/parse (slurp "spec/proposal.medl"))
          expected (edn/read-string (slurp "spec/proposal.clj"))]
      (is (= (p/normalize expected) (p/normalize actual))))))
