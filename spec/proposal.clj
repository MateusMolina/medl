[:doc {:title "medl — initial syntax proposal"}

 [:p "This document proposes the initial syntax for "
     [:b "medl"] ", a markdown notation expressed in "
     [:link {:href "https://github.com/edn-format/edn"} "EDN"] ". "
     "It is itself written in medl, so the file you are reading is its "
     "own worked example (see " [:ref :dogfooding] ") — every block "
     "described below is also " [:i "used"] " below."]

 [:sec {:id :principles :title "Principles"}

  [:p "medl honors the three principles stated in " [:ref :about] ":"]

  [:ul
   [:li [:b "easy referentiability"] " — every block accepts an "
        [:code ":id"] " and can be linked with " [:code "[:ref ...]"]
        " or the " [:code "[[:...]]"] " shorthand."]
   [:li [:b "consistent blocks"] " — every block has the shape "
        [:code "[tag attrs? & children]"] ", no special cases."]
   [:li [:b "write EDN anywhere"] " — a medl document is plain EDN, so "
        "any block may be written literally in prose; forms like "
        [:code "[:b ...]"] " or " [:code "{:id ...}"] " are read as-is."]]]

 [:sec {:id :document :title "Document"}

  [:p "A medl document is a single top-level EDN form rooted at "
      [:code ":doc"] ". The optional attribute map carries document-level "
      "metadata (" [:code ":title"] ", " [:code ":authors"] ", "
      [:code ":lang"] ") — the title of " [:i "this"] " document is set "
      "in the frontmatter at the very top of the file, and everything "
      "after it is a child of " [:code ":doc"] ". The document's "
      "reference keyword is derived from the file's basename — "
      [:code "proposal.md"] " is the doc " [:code ":proposal"] " — so "
      [:code ":id"] " is never set on " [:code ":doc"] " itself. The "
      "source " [:code ".md"] " has no top-level " [:code "#"] " heading; "
      "the title lives in the frontmatter and " [:code "#"]
      " is reserved for sections."]]

 [:sec {:id :block-shape :title "Block shape"}

  [:p "Every block is a vector. The first item is a keyword tag. "
      "The second item, if a map, is the attribute map. All remaining "
      "items are children — either strings (text) or nested blocks."]

  [:quote {:id :shape-grammar}
   "[tag {attr-key attr-val ...}? & children]"]

  [:p "Two attributes are reserved on every block: " [:code ":id"]
      " (a keyword scoped to the current document) and "
      [:code ":class"] " (a keyword, or vector of keywords, for "
      "classifying the block). Any other attribute — "
      [:code ":author"] ", " [:code ":revised"] ", " [:code ":tags"]
      " — is carried into the compiled block unchanged. A block that sets "
      "both reserved attributes is written "
      [:code "[:p {:id :intro :class :lead} ...]"] "."]]

 [:sec {:id :blocks :title "Blocks"}

  [:p "The blocks in this section are not merely described — each one "
      "is exercised as live content somewhere in this document, so "
      "compiling the spec is itself a test of every block kind."]

  [:sec {:title "Sections"}
   [:p "Headings in the markdown source open " [:code ":sec"] " blocks "
       "in the compiled tree. Heading level controls nesting depth — "
       [:code "# T"] " opens a top-level section, " [:code "## T"]
       " nests one level deeper, and so on. Each compiled " [:code ":sec"]
       " carries its heading text as a required " [:code ":title"]
       " attribute; an " [:code ":id"] " (or any other attribute) is "
       "attached by writing an EDN map adjacent to the heading. So a "
       "heading and its map:"]
   [:code-block {:lang :edn}
    "## Methods\n{:id :methods}"]
   [:p "compiles to:"]
   [:code-block {:lang :edn}
    "[:sec {:id :methods :title \"Methods\"}\n ...]"]]

  [:sec {:title "Paragraph"}
   [:p [:code "[:p & inlines]"] " — strings and inline blocks interleaved. "
       "Paragraphs are separated by a blank line, LaTeX-style: a single "
       "line break continues the current paragraph (joined as a space), "
       "and a blank line starts the next. Whitespace inside a string is "
       "kept verbatim. Every paragraph in this document, this one "
       "included, is a " [:code ":p"] "."]]

  [:sec {:title "Lists"}
   [:p "Itemized lists are " [:code "[:ul & items]"] ", enumerated lists "
       [:code "[:ol & items]"] ", and each item is "
       [:code "[:li & children]"] " which may nest further lists:"]
   [:ul
    [:li [:code ":ul"] " — an itemized list"]
    [:li [:code ":ol"] " — an enumerated list, like the numbered rules under "
         [:ref :refs]]
    [:li [:code ":li"] " — a list item, which may nest:"
     [:ol
      [:li "a first nested step"]
      [:li "a second nested step"]]]]]

  [:sec {:title "Table"}
   [:p "Tables mirror the HTML model: "
       [:code "[:table [:thead [:tr [:th ...] ...]] [:tbody [:tr [:td ...] ...] ...]]"]
       ". A " [:code ":caption"] " child is permitted as the first or last "
       "child of a " [:code ":table"] ". The reference table under "
       [:ref {:display "the inline catalogue"} :inlines]
       " is a live example written in markdown's pipe "
       "syntax; here is the same model written as literal EDN, with a caption:"]
   [:table {:id :lisps}
    [:caption "Lisps and the years they appeared"]
    [:thead [:tr [:th "language"] [:th "year"]]]
    [:tbody
     [:tr [:td "Clojure"] [:td "2007"]]
     [:tr [:td "EDN"] [:td "2012"]]]]]

  [:sec {:title "Quote"}
   [:p [:code "[:quote & blocks]"] " is a blockquote; attribution goes in a "
       "trailing " [:code "[:cite \"...\"]"] " child. Written as literal "
       "EDN, the live quote is:"]
   [:quote
    [:p "Simplicity is prerequisite for reliability."]
    [:cite "Edsger W. Dijkstra"]]]

  [:sec {:title "Figure"}
   [:p [:code "[:figure {:src \"path\" :alt \"...\"} & caption]"]
       " — caption children are inline. Figures should always carry an "
       [:code ":id"] " so they can be referred to from prose, as in "
       [:ref :pipeline] ":"]
   [:figure {:id :pipeline :src "img/pipeline.svg" :alt "the medl compiler pipeline"}
    "Figure 1. A " [:code ".md"] " source compiles to the EDN tree saved as "
    [:code "proposal.clj"] "."]]

  [:sec {:title "Code and math"}
   [:p "Two markdown notations produce code: an inline " [:code "`...`"]
       " span is a " [:code "[:code \"...\"]"] " block, and a "
       "triple-backtick fence tagged with a language is a "
       [:code "[:code-block {:lang :lang} \"...\"]"] " whose body is a "
       "single string. " [:code ":lang"] " is a keyword (not a free-form "
       "string) so it stays referentiable:"]
   [:code-block {:lang :clojure}
    "(defn greet [name]\n  (str \"hello, \" name))"]
   [:p "Math is just code with a " [:code ":lang :math"] " attribute: an "
       "inline " [:code "$...$"] " span compiles to "
       [:code "[:code {:lang :math} \"...\"]"] " and a " [:code "$$...$$"]
       " block to " [:code "[:code-block {:lang :math} \"...\"]"] ". So a "
       "block has arity " [:code {:lang :math} "n \\geq 1"]
       ", and the maximum section depth of a document is:"]
   [:code-block {:lang :math}
    "d_{\\max} = \\max_{s} \\operatorname{depth}(s)"]]

  [:sec {:title "Eval"}
   [:p [:code "[:eval (f & args)]"] " — its only child is an EDN list, "
       "handed unevaluated to an upstream component that understands EDN. "
       "The inline shorthand " [:code "!(...)"] " writes one in prose; see "
       "the computed value under " [:ref :inlines] "."]
   [:p "medl never evaluates; it only records the author's intent in the "
       "shape, and an upstream host (renderer or REPL) decides what to run. "
       "The " [:code ":id"] " selects between two splice semantics:"]
   [:ul
    [:li [:b "replace"] " — a bare " [:code "!(...)"] " or " [:code ":eval"]
         " " [:i "without"] " an " [:code ":id"]
         " is substituted by its value; the source does not survive in the tree."]
    [:li [:b "cell"] " — " [:code "[:eval {:id :x} (expr)]"]
         " keeps its source and the host splices a sibling "
         [:code "[:result {:eval :x} value]"]
         " next to it, à la a notebook cell. The result is regenerated and "
         "cached, never hand-edited."]]
   [:p "So no id means replace, an id means cell — the same referentiability "
       "principle that names every other block."]]

  [:sec {:title "Task" :id :task-block}
   [:p [:code "[:task {:status :open|:closed} & children]"] " is a checklist "
       "item. The markdown shorthand is a checkbox bullet: " [:code "- [ ]"]
       " opens a task with " [:code ":status :open"] " and " [:code "- [x]"]
       " (the " [:code "x"] " is case-insensitive) one with "
       [:code ":status :closed"] ". With no checkbox the bullet is an ordinary "
       [:code ":li"] ". " [:code ":status"] " defaults to " [:code ":open"] "."]
   [:ul
    [:task {:status :open} "an open task — " [:code "[:task {:status :open} ...]"]]
    [:task {:status :closed} "a closed task — "
     [:code "[:task {:status :closed} ...]"]]]]]

 [:sec {:id :inlines :title "Inline blocks"}

  [:p "Inline blocks nest inside another block and interleave with text. "
      "Each carries a markdown shorthand alongside its EDN form:"]

  [:table {:id :inlines-table}
   [:thead [:tr [:th "tag"] [:th "markdown"] [:th "meaning"]]]
   [:tbody
    [:tr [:td [:code ":b"]]    [:td [:code "**...**"]] [:td "bold"]]
    [:tr [:td [:code ":i"]]    [:td [:code "*...*"]]   [:td "italic"]]
    [:tr [:td [:code ":s"]]    [:td [:code "~~...~~"]] [:td "strikethrough"]]
    [:tr [:td [:code ":code"]] [:td [:code "$...$"]]
         [:td "inline code (backticks); " [:code "$...$"] " sets " [:code ":lang :math"]]]
    [:tr [:td [:code ":link"]] [:td [:code "[text](url)"]]
         [:td "external link with " [:code ":href"]]]
    [:tr [:td [:code ":ref"]]  [:td [:code "[[:id]]"]]
         [:td "internal reference; see " [:ref :refs]]]
    [:tr [:td [:code ":eval"]] [:td [:code "!(...)"]]
         [:td "inline eval; the list goes to an upstream component"]]]]

  [:p "This sentence exercises them all as live content: " [:b "bold"] ", "
      [:i "italic"] ", " [:s "struck through"] ", " [:code "inline code"]
      ", the equation " [:code {:lang :math} "e = mc^2"] ", an "
      [:link {:href "https://clojure.org"} "external link"] ", an "
      "internal pointer to " [:ref :blocks] ", and a computed "
      [:eval (inc 1)] "."]]

 [:sec {:id :edn-in-prose :title "EDN in prose"}

  [:p "EDN forms written directly in prose are read in place, so any "
      "block can be authored as a literal vector — the third principle "
      "at work. Two rules govern how prose is read:"]

  [:ol
   [:li "a balanced " [:code "[...]"] " whose first item is a keyword "
        "is read as a block and kept in place "
        "(e.g. " [:code "[:b \"emphatic\"]"] "); multi-line forms — like "
        "the table and figure above — are fine"]
   [:li "a balanced " [:code "{...}"] " adjacent to a block is read as an "
        "attribute map and attached to that block "
        "(e.g. " [:code "{:id :intro :author \"ada\"}"] " after a heading)"]]

  [:p "Besides those, markdown links " [:code "[text](url)"] ", the "
      [:code "[[:...]]"] " reference shorthand, and the " [:code "!(...)"]
      " eval shorthand are recognised; anything else inside brackets or "
      "braces is left as text. To write a literal "
      "bracket or brace in prose, escape it: " [:code "\\["] ", "
      [:code "\\]"] ", " [:code "\\{"] ", " [:code "\\}"] "."]

  [:p "A line whose first non-space characters are " [:code ";;"]
      " is a comment and is dropped. A single " [:code ";"]
      " in prose is literal text — prose is " [:b "not"]
      " read by a vanilla EDN reader, so a semicolon never eats the rest of "
      "the line. Inside an EDN-literal island normal EDN applies, where "
      [:code ";"] " and " [:code "#_"] " are the comment forms."]

  [:p "Indentation adds children. After a non-" [:code "#"]
      " block opener, every following line indented deeper than that "
      "opener's own column becomes its child — the EDN form is read first, "
      "then indentation applies to what follows. A line at the opener's "
      "column or shallower closes it; blank lines do not close. Deeper bare "
      "text becomes " [:code ":p"] " children and a deeper block opener "
      "nests, so a caption, a list of sub-items, or a whole subtree can be "
      "written by indentation instead of nesting EDN by hand:"]

  [:code-block {:lang :edn}
   "[:activity {:id :a}]\n    This prose is a child of :a.\n\n    [:figure {:id :f :src \"x.png\"}]\n        And this caption is a child of :f."]

  [:p "Indentation detection uses a Python-style indent stack (one "
      [:code "INDENT"] " per deeper column, " [:code "DEDENT"]
      " on the way out); tabs are allowed but normalized to a fixed width "
      "so mixed tabs and spaces never mislead it."]

  [:p "EDN attribute maps are arbitrary, so authors can tag sections "
      "with whatever they want:"]

  [:code-block {:lang :edn}
   "# Methodology\n{:id :methodology\n :author \"grace\"\n :revised #inst \"2026-05-12\"\n :tags #{:draft :rfc-pending}}"]

  [:p "compiles to:"]

  [:code-block {:lang :edn}
   "[:sec {:id :methodology\n       :author \"grace\"\n       :revised #inst \"2026-05-12\"\n       :tags #{:draft :rfc-pending}\n       :title \"Methodology\"}\n ...]"]

  [:p "This behavior is generalizable everywhere. For example"]

  [:p {:id :a-par} "This is a " [:b {:id :bold-text} "paragraph"] " and this is a " [:code {:lang :java} "code()"] "."] [:p [:ref :a-par] " has " [:ref :bold-text] " and a java code block that is not referentiable."]]

 [:sec {:id :refs :title "Internal references"}

  [:p "A reference is the " [:code ":ref"] " block. Its child is the "
      "target — a single keyword, or a vector of keywords for several "
      "targets at once — and an optional " [:code ":display"] " attribute "
      "tunes how it is presented. In full:"]

  [:ul
   [:li [:code "[:ref :id]"] " — one target"]
   [:li [:code "[:ref [:id1 :file/id2]]"] " — several targets"]
   [:li [:code "[:ref {:display \"see here\"} :id]"]
        " — a string " [:code ":display"] " overrides the label with an alias"]
   [:li [:code "[:ref {:display :plural} :id]"]
        " — a keyword " [:code ":display"] " is a presentation hint, "
        "carried through unchanged for downstream impls"]]

  [:p "The " [:code "[[:...]]"] " shorthand covers all of these. Every target "
      "inside " [:code "[[ ]]"] " is a " [:code ":"] "-prefixed keyword ("
      [:code "[[:id]]"] ", " [:code "[[:file/id]]"]
      ") — refs " [:i "are"] " keywords, so they look like keywords, with no "
      "wiki-link special casing. Targets are space-separated, and an optional "
      [:code "|"] " introduces the " [:code ":display"]
      " value (a leading " [:code ":"] " makes it a keyword, otherwise it is "
      "a string):"]

  [:ul
   [:li [:code "[[:id]]"] " → " [:code "[:ref :id]"]
        " — a target in the current document"]
   [:li [:code "[[:file/id]]"] " → " [:code "[:ref :file/id]"]
        " — the target " [:code "id"] " in " [:code "file.md"]]
   [:li [:code "[[:path/to/file]]"] " → " [:code "[:ref :file]"]
        " — that document as a whole"]
   [:li [:code "[[:id1 :file/id2 :otherfile/id3]]"] " → "
        [:code "[:ref [:id1 :file/id2 :otherfile/id3]]"] " — several targets"]
   [:li [:code "[[:id|alias text]]"] " → "
        [:code "[:ref {:display \"alias text\"} :id]"] " — string alias"]
   [:li [:code "[[:id|:plural]]"] " → "
        [:code "[:ref {:display :plural} :id]"] " — keyword hint"]]

  [:p "Rules:"]

  [:ol
   [:li "the target " [:code ":id"] " is a "
        [:b "simple keyword"] " scoped to the current document "
        "(e.g. " [:code ":principles"] ", " [:code ":inlines-table"] "); "
        "duplicates within a file are a lint error"]
   [:li "cross-document references use a " [:b "namespaced keyword"]
        " of the form " [:code ":doc/id"] " — the namespace is the target "
        "doc's basename, so only the basename of a "
        [:code "[[:path/to/file/id]]"] " shorthand is significant "
        "(e.g. " [:code ":about/principles"] " resolves to "
        [:code "principles"] " in " [:code "about.md"] ")"]
   [:li "a bare doc keyword (" [:code ":about"] ", " [:code ":proposal"]
        ") refers to the document as a whole; doc identity is the "
        "filename, so " [:code ":doc"] " never carries " [:code ":id"]]
   [:li "with no string " [:code ":display"] ", the label is taken from "
        "the target (section title, figure caption, table caption, "
        "document title …); a keyword " [:code ":display"] " such as "
        [:ref {:display :short} :principles] " is carried through "
        "untouched for impls that want a compact or otherwise styled label"]
   [:li "an unresolved " [:code ":ref"] " is a lint error, not a "
        "silent fallback"]]]

 [:sec {:id :dogfooding :title "Dogfooding"}

  [:p "This proposal is itself a medl document, and it deliberately "
      [:i "uses"] " every block it defines — the reference table under "
      [:ref :inlines] ", the figure " [:ref :pipeline] ", the blockquote "
      "and its attribution, the nested lists, and the math above are all "
      "live content, not transcriptions. Verifying that the spec still "
      "compiles to well-formed EDN — and that every " [:code ":ref"]
      " resolves — is the acceptance test for any change to the syntax: "
      "if " [:ref [:about :proposal]]
      " stop resolving, the change is rejected."]]

 [:sec {:id :open-questions :title "Open questions"}

  [:ul
   [:li "should " [:code ":code-block"] " allow a vector of strings for "
        "line-addressable highlighting, or stay single-string?"]
   [:li "do we need a dedicated " [:code ":footnote"] " block, or is "
        [:code ":ref"] " into a trailing notes section sufficient?"]
   [:li "should an inline EDN map (" [:code "{:a 1}"] ") ever be allowed "
        "as a child block, or stay attribute-only forever?"]
   [:li "do we permit reader metadata (" [:code "^{:id :x}"]
        ") as an alternative to inline maps?"]]]]
