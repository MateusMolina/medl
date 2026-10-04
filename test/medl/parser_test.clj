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

(deftest underscore-emphasis
  (testing "`_…_` is italic and `__…__` is bold, alongside the `*` forms"
    (is (= [[:i "italic"]] (inlines "_italic_")))
    (is (= [[:b "bold"]] (inlines "__bold__")))
    (is (= ["a " [:i "b"] " c " [:b "d"] "."] (inlines "a _b_ c __d__."))))
  (testing "the CommonMark intraword rule leaves identifiers untouched"
    (is (= ["call some_var here"] (inlines "call some_var here")))
    (is (= ["x_1 and y_2"] (inlines "x_1 and y_2")))
    (is (= ["_a_b"] (inlines "_a_b"))
        "no closer at a word boundary, so nothing emphasises")))

(deftest inline-links
  (is (= [[:link {:href "https://clojure.org"} "external link"]]
         (inlines "[external link](https://clojure.org)")))
  (is (= ["see " [:link {:href "u"} "here"] "."] (inlines "see [here](u)."))))

(deftest references
  (is (= [[:ref :id]] (inlines "@id")))
  (is (= [[:ref :file/id]] (inlines "@file/id")))
  (is (= ["see " [:ref :intro] "."] (inlines "see @intro."))
      "a trailing sentence period is prose, not part of the ref")
  (is (= [[:ref [:a :b :c]]] (inlines "[@a @b @c]"))
      "a bracket group of several targets becomes one multi-target ref")
  (is (= [[:ref {:display "alias text"} :id]] (inlines "[@id|alias text]"))
      "a spaced display lives in the bracket group")
  (is (= [[:ref {:display "alias"} :id]] (inlines "@id|\"alias\""))
      "a quoted single-word alias rides the bare form")
  (is (= [[:ref {:display :plural} :id]] (inlines "@id:plural"))
      "a : selector names an attribute of the target")
  (is (= [[:ref {:display :plural} :id] "."] (inlines "@id:plural."))
      "trailing punctuation stays in the prose, not the attribute selector")
  (is (= ["(" [:ref {:display :short} :id] ")."] (inlines "(@id:short)."))
      "a closing paren and period after a selector are prose")
  (is (= [[:ref {:display :command/pl} :id]] (inlines "@id|pl"))
      "a bare word after | is a renderer command in the implicit command namespace")
  (is (= [[:ref {:display :command/pl} :id] ","] (inlines "@id|pl,"))
      "trailing punctuation after a command stays in the prose")
  (is (= [[:ref {:display "alias"} :id] ","] (inlines "@id|\"alias\","))
      "a trailing comma after a quoted alias is prose")
  (is (= [[:ref [:about :proposal]]] (inlines "[@about @proposal]")))
  (is (= ["email a@b.co"] (inlines "email a@b.co"))
      "an `@` mid-word (an email) is not a reference"))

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
  ;; `##`/`###` so a leading `#` is not promoted to the doc title (@disc009/iss-firstheader)
  (is (= [:doc {}
          [:sec {:id :a :title "A"}
           [:p "x"]
           [:sec {:title "B"} [:p "y"]]]]
         (p/parse "## A\n{:id :a}\n\nx\n\n### B\n\ny"))))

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
           (p/parse "- [ ] see @x")))))

(deftest inline-attribute-maps
  (testing "a {...} adjacent to an inline block attaches as its attributes"
    (is (= [[:b {:id :bold-text} "paragraph"]] (inlines "**paragraph** {:id :bold-text}")))
    (is (= [[:code {:lang :java} "code()"]] (inlines "`code()` {:lang :java}")))
    (is (= ["x " [:ref {:class :nav} :a] " y"] (inlines "x @a {:class :nav} y"))))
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
           (p/parse (str "This is a **paragraph** {#bold-text} and this is a `code()` {:lang :java}.\n"
                         "{#a-par}\n\n"
                         "@a-par has @bold-text and a java code block that is not referentiable."))))))

(deftest id-shorthand
  (testing "`{#id}` is shorthand for an `{:id …}` attribute map"
    (is (= [:doc {} [:sec {:id :methods :title "Methods"} [:p "x"]]]
           (p/parse "## Methods\n{#methods}\n\nx")))
    (is (= [:doc {} [:sec {:id :m :class [:lead] :title "M"} [:p "y"]]]
           (p/parse "## M\n{#m :class :lead}\n\ny"))
        "keys after the id ride along in the same map"))
  (testing "the `#{…}` set and reader discard `#_` are not id shorthand"
    (is (= [:doc {} [:data {:tags #{:a :b}}]]
           (p/parse "[:data {:tags #{:a :b}}]")))))

(deftest class-shorthand
  (testing "`.name` inside an attribute map builds a `:class` vector, in order"
    (is (= [:doc {} [:sec {:id :a :class [:x :y] :title "A"} [:p "z"]]]
           (p/parse "## A\n{#a .x .y}\n\nz")))
    (is (= [:doc {} [:sec {:id :a :class [:lead :big] :author :mm :title "A"} [:p "z"]]]
           (p/parse "## A\n{#a .lead .big :author :mm}\n\nz"))
        "explicit keys after the class run ride along"))
  (testing "`.` fires only inside a `{…}` map, never in `:eval` interop or numbers"
    (is (= [:doc {} [:eval '(foo .bar baz)]]
           (p/parse "[:eval (foo .bar baz)]")))
    (is (= [:doc {} [:data {:ratio 3.14}]]
           (p/parse "[:data {:ratio 3.14}]")))))

(deftest references-in-attribute-values
  (testing "the `@`/`[@…]` sigils compile inside EDN islands and attribute maps"
    (is (= [:doc {} [:rel {:from [:ref :req-1] :to [:ref [:test-a :test-b]]}]]
           (p/parse "[:rel {:from @req-1 :to [@test-a @test-b]}]")))))

(deftest code-block-attributes
  (testing "an attribute map on the fence info line attaches to the :code-block"
    (is (= [:doc {} [:code-block {:lang :clojure :id :x} "(foo)"]]
           (p/parse "```clojure {#x}\n(foo)\n```")))
    (is (= [:doc {} [:code-block {:lang :clojure :id :x} "(foo)"]]
           (p/parse "```clojure {:id :x}\n(foo)\n```")))
    (is (= [:doc {} [:code-block {:id :x} "(foo)"]]
           (p/parse "```{#x}\n(foo)\n```"))
        "a fence with attributes but no language"))
  (testing "an attribute map on the line after a fence also attaches (adjacency)"
    (is (= [:doc {} [:code-block {:lang :clojure :id :x :caption "c"} "(foo)"]]
           (p/parse "```clojure\n(foo)\n```\n{#x :caption \"c\"}"))))
  (testing "a plain fence is unchanged"
    (is (= [:doc {} [:code-block {:lang :clojure} "(foo)"]]
           (p/parse "```clojure\n(foo)\n```")))
    (is (= [:doc {} [:code-block "(foo)"]]
           (p/parse "```\n(foo)\n```")))))

(deftest semicolon-comments
  (testing "a `;;` line inside a paragraph is a :comment where it occurs (D2, D11)"
    (is (= [:doc {} [:p "before" [:comment "this is a comment"] " after"]]
           (p/parse "before\n;; this is a comment\nafter"))))
  (testing "a single `;` in prose is literal text, not a comment"
    (is (= [:doc {} [:p "see here; then there"]]
           (p/parse "see here; then there"))))
  (testing "a comment line between paragraphs does not merge them"
    (is (= [:doc {} [:p "one"] [:comment "note"] [:p "two"]]
           (p/parse "one\n\n;; note\n\ntwo"))))
  (testing "a trailing `;;` closes the line (@disc010/iss-trailing-comment, D1)"
    (is (= [:doc {} [:p "Consider " [:ref :a] ":" [:comment "complete."]]]
           (p/parse "Consider @a: ;; complete.")))
    (is (= [:doc {} [:p "line one" [:comment "note"] " line two."]]
           (p/parse "line one ;; note\nline two."))))
  (testing "on an opener line the note is the block's first child"
    (is (= [:doc {} [:def {:id :a :title "A"} [:comment "why"]]]
           (p/parse "[:def {#a}] A ;; why"))))
  (testing "`;;` inside code, math, a string, or glued to a word is not a comment"
    (is (= [:doc {} [:p "a;;b " [:code "x ;; y"] " " [:code {:lang :math} "p ;; q"]]]
           (p/parse "a;;b `x ;; y` $p ;; q$")))
    (is (= [:doc {} [:p "s ;; t"]] (p/parse "[:p \"s ;; t\"]"))))
  (testing "a `;;` line between items attaches to the item above; the list stays one"
    (is (= [:doc {} [:ol [:li "a" [:comment "n"]] [:li "b"]]]
           (p/parse "1. a\n;; n\n2. b")))))

(deftest class-normalization
  ;; @disc010/iss-classes (D5): `:class` is always a vector; the tag is not written in
  (is (= [:sec {:id :a :class [:ref]}] (nth (p/parse "[:sec {#a :class :ref}]") 2)))
  (is (= [:sec {:id :a :class [:ref]}] (nth (p/parse "[:sec {#a :class #{:ref}}]") 2)))
  (is (= [:sec {:id :a :class [:ref]}] (nth (p/parse "[:sec {#a .ref}]") 2)))
  (is (= [:sec {:id :a :class [:ref :sec]}] (nth (p/parse "[:sec {#a :class [:ref :sec]}]") 2))))

(deftest nesting-rule
  ;; @disc010/nesting-rule — the case catalogue
  (let [body #(vec (drop 2 (p/parse %)))]
    (testing "C2 deeper prose is a child :p"
      (is (= [[:p "a" [:p "b"]]] (body "a\n    b"))))
    (testing "C3 / C11 / C15 a paragraph's own children close it: prose after them is a new :p"
      (is (= [[:p "a" [:p "b"]] [:p "c"]] (body "a\n    b\nc")))
      (is (= [[:p "text" [:fig {:title "Cap"}]] [:p "more"]] (body "text\n    [:fig] Cap\nmore")))
      (is (= [[:p "Intro:" [:ul [:li "a"] [:li "b"]]] [:p "after"]] (body "Intro:\n    - a\n    - b\nafter"))))
    (testing "an indented outline keeps its siblings apart (the disc template's Process section)"
      (is (= [[:p "Agents:"
               [:p "Command a:" [:p "Do this."]]
               [:p "Command b:" [:ol [:li "one"] [:li "two"]]]]]
             (body "Agents:\n    Command a:\n        Do this.\n    Command b:\n        1. one\n        2. two"))))
    (testing "C4 / C5 / C12 blocks at the same indent are siblings; block and prose never merge"
      (is (= [[:p "Intro:"] [:ul [:li "a"] [:li "b"]]] (body "Intro:\n- a\n- b")))
      (is (= [[:ul [:li "a"] [:li "b"]] [:p "after"]] (body "- a\n- b\nafter")))
      (is (= [[:p "text"] [:fig {:title "Cap"}] [:p "more"]] (body "text\n[:fig] Cap\nmore"))))
    (testing "C6 a deeper line under an item is its child and does not end the list"
      (is (= [[:ol [:li "one" [:p "more"]] [:li "two"]]] (body "1. one\n    more\n2. two"))))
    (testing "C7 a blank line ends a list; the next keeps its literal number (D4, D9)"
      (is (= [[:ol [:li "a"]] [:ol {:start 2} [:li "b"]]] (body "1. a\n\n2. b")))
      (is (= [[:ol {:start 3} [:li "three"] [:li "four"]]] (body "3. three\n4. four"))))
    (testing "C8 / C10 openers at the same indent are siblings"
      (is (= [[:cite {:id :x :title "X"}] [:cite {:id :y :title "Y"}]] (body "[:cite {#x}] X\n[:cite {#y}] Y")))
      (is (= [[:def {:id :a :title "A"} [:p "body"]] [:p "after"]] (body "[:def {#a}] A\n    body\nafter"))))
    (testing "an explicit [:p] is a block: it never merges with prose"
      (is (= [[:p {:title "Hello"}] [:p "world"]] (body "[:p] Hello\nworld"))))))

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
