{:title "medl — initial syntax proposal"}

This document proposes the initial syntax for **medl**, a markdown notation expressed in [EDN](https://github.com/edn-format/edn). It is itself written in medl, so the file you are reading is its own worked example (see [[dogfooding]]) — every block described below is also *used* below.

# Principles
{:id :principles}

medl honors the three principles stated in [[about]]:

- **easy referentiability** — every block accepts an `:id` and can be linked with `[:ref ...]` or the `[[...]]` shorthand.
- **consistent blocks** — every block has the shape `[tag attrs? & children]`, no special cases.
- **write EDN anywhere** — a medl document is plain EDN, so any block may be written literally in prose; forms like `[:b ...]` or `{:id ...}` are read as-is.

# Document
{:id :document}

A medl document is a single top-level EDN form rooted at `:doc`. The optional attribute map carries document-level metadata (`:title`, `:authors`, `:lang`) — the title of *this* document is set in the frontmatter at the very top of the file, and everything after it is a child of `:doc`. The document's reference keyword is derived from the file's basename — `proposal.md` is the doc `:proposal` — so `:id` is never set on `:doc` itself. The source `.md` has no top-level `#` heading; the title lives in the frontmatter and `#` is reserved for sections.

# Block shape
{:id :block-shape}

Every block is a vector. The first item is a keyword tag. The second item, if a map, is the attribute map. All remaining items are children — either strings (text) or nested blocks.

> [tag {attr-key attr-val ...}? & children]
{:id :shape-grammar}

Two attributes are reserved on every block: `:id` (a keyword scoped to the current document) and `:class` (a keyword, or vector of keywords, for classifying the block). Any other attribute — `:author`, `:revised`, `:tags` — is carried into the compiled block unchanged. A block that sets both reserved attributes is written `[:p {:id :intro :class :lead} ...]`.

# Blocks
{:id :blocks}

The blocks in this section are not merely described — each one is exercised as live content somewhere in this document, so compiling the spec is itself a test of every block kind.

## Sections

Headings in the markdown source open `:sec` blocks in the compiled tree. Heading level controls nesting depth — `# T` opens a top-level section, `## T` nests one level deeper, and so on. Each compiled `:sec` carries its heading text as a required `:title` attribute; an `:id` (or any other attribute) is attached by writing an EDN map adjacent to the heading. So a heading and its map:

```edn
## Methods
{:id :methods}
```

compiles to:

```edn
[:sec {:id :methods :title "Methods"}
 ...]
```

## Paragraph

`[:p & inlines]` — strings and inline blocks interleaved. Paragraphs are separated by a blank line, LaTeX-style: a single line break continues the current paragraph (joined as a space), and a blank line starts the next. Whitespace inside a string is kept verbatim. Every paragraph in this document, this one included, is a `:p`.

## Lists

Itemized lists are `[:ul & items]`, enumerated lists `[:ol & items]`, and each item is `[:li & children]` which may nest further lists:

- `:ul` — an itemized list
- `:ol` — an enumerated list, like the numbered rules under [[refs]]
- `:li` — a list item, which may nest:
  1. a first nested step
  2. a second nested step

## Table

Tables mirror the HTML model: `[:table [:thead [:tr [:th ...] ...]] [:tbody [:tr [:td ...] ...] ...]]`. A `:caption` child is permitted as the first or last child of a `:table`. The reference table under [[inlines|the inline catalogue]] is a live example written in markdown's pipe syntax; here is the same model written as literal EDN, with a caption:

[:table {:id :lisps}
 [:caption "Lisps and the years they appeared"]
 [:thead [:tr [:th "language"] [:th "year"]]]
 [:tbody
  [:tr [:td "Clojure"] [:td "2007"]]
  [:tr [:td "EDN"] [:td "2012"]]]]

## Quote

`[:quote & blocks]` is a blockquote; attribution goes in a trailing `[:cite "..."]` child. Written as literal EDN, the live quote is:

[:quote
 [:p "Simplicity is prerequisite for reliability."]
 [:cite "Edsger W. Dijkstra"]]

## Figure

`[:figure {:src "path" :alt "..."} & caption]` — caption children are inline. Figures should always carry an `:id` so they can be referred to from prose, as in [[pipeline]]:

[:figure {:id :pipeline :src "img/pipeline.svg" :alt "the medl compiler pipeline"}
 "Figure 1. A " [:code ".md"] " source compiles to the EDN tree saved as " [:code "proposal.clj"] "."]

## Code and math

Two markdown notations produce code: an inline `` `...` `` span is a `[:code "..."]` block, and a triple-backtick fence tagged with a language is a `[:code-block {:lang :lang} "..."]` whose body is a single string. `:lang` is a keyword (not a free-form string) so it stays referentiable:

```clojure
(defn greet [name]
  (str "hello, " name))
```

Math is just code with a `:lang :math` attribute: an inline `$...$` span compiles to `[:code {:lang :math} "..."]` and a `$$...$$` block to `[:code-block {:lang :math} "..."]`. So a block has arity $n \geq 1$, and the maximum section depth of a document is:

$$ d_{\max} = \max_{s} \operatorname{depth}(s) $$

## Eval

`[:eval (f & args)]` — its only child is an EDN list, handed unevaluated to an upstream component that understands EDN. The inline shorthand `!(...)` writes one in prose; see the computed value under [[inlines]].

# Inline blocks
{:id :inlines}

Inline blocks nest inside another block and interleave with text. Each carries a markdown shorthand alongside its EDN form:

| tag      | markdown          | meaning                                          |
|----------|-------------------|--------------------------------------------------|
| `:b`     | `**...**`         | bold                                             |
| `:i`     | `*...*`           | italic                                           |
| `:s`     | `~~...~~`         | strikethrough                                    |
| `:code`  | `$...$`           | inline code (backticks); `$...$` sets `:lang :math` |
| `:link`  | `[text](url)`     | external link with `:href`                       |
| `:ref`   | `[[id]]`          | internal reference; see [[refs]]                 |
| `:eval`  | `!(...)`          | inline eval; the list goes to an upstream component |
{:id :inlines-table}

This sentence exercises them all as live content: **bold**, *italic*, ~~struck through~~, `inline code`, the equation $e = mc^2$, an [external link](https://clojure.org), an internal pointer to [[blocks]], and a computed !(inc 1).

# EDN in prose
{:id :edn-in-prose}

EDN forms written directly in prose are read in place, so any block can be authored as a literal vector — the third principle at work. Two rules govern how prose is read:

1. a balanced `[...]` whose first item is a keyword is read as a block and kept in place (e.g. `[:b "emphatic"]`); multi-line forms — like the table and figure above — are fine
2. a balanced `{...}` adjacent to a block is read as an attribute map and attached to that block (e.g. `{:id :intro :author "ada"}` after a heading)

Besides those, markdown links `[text](url)`, the `[[...]]` reference shorthand, and the `!(...)` eval shorthand are recognised; anything else inside brackets or braces is left as text. To write a literal bracket or brace in prose, escape it: `\[`, `\]`, `\{`, `\}`.

EDN attribute maps are arbitrary, so authors can tag sections with whatever they want:

```edn
# Methodology
{:id :methodology
 :author "grace"
 :revised #inst "2026-05-12"
 :tags #{:draft :rfc-pending}}
```

compiles to:

```edn
[:sec {:id :methodology
       :author "grace"
       :revised #inst "2026-05-12"
       :tags #{:draft :rfc-pending}
       :title "Methodology"}
 ...]
```

# Internal references
{:id :refs}

A reference is the `:ref` block. Its child is the target — a single keyword, or a vector of keywords for several targets at once — and an optional `:display` attribute tunes how it is presented. In full:

- `[:ref :id]` — one target
- `[:ref [:id1 :file/id2]]` — several targets
- `[:ref {:display "see here"} :id]` — a string `:display` overrides the label with an alias
- `[:ref {:display :plural} :id]` — a keyword `:display` is a presentation hint, carried through unchanged for downstream impls

The `[[...]]` shorthand covers all of these. Targets are space-separated, and an optional `|` introduces the `:display` value (a leading `:` makes it a keyword, otherwise it is a string):

- `[[id]]` → `[:ref :id]` — a target in the current document
- `[[file/id]]` → `[:ref :file/id]` — the target `id` in `file.md`
- `[[path/to/file]]` → `[:ref :file]` — that document as a whole
- `[[id1 file/id2 otherfile/id3]]` → `[:ref [:id1 :file/id2 :otherfile/id3]]` — several targets
- `[[id|alias text]]` → `[:ref {:display "alias text"} :id]` — string alias
- `[[id|:plural]]` → `[:ref {:display :plural} :id]` — keyword hint

Rules:

1. the target `:id` is a **simple keyword** scoped to the current document (e.g. `:principles`, `:inlines-table`); duplicates within a file are a lint error
2. cross-document references use a **namespaced keyword** of the form `:doc/id` — the namespace is the target doc's basename, so only the basename of a `[[path/to/file/id]]` shorthand is significant (e.g. `:about/principles` resolves to `principles` in `about.md`)
3. a bare doc keyword (`:about`, `:proposal`) refers to the document as a whole; doc identity is the filename, so `:doc` never carries `:id`
4. with no string `:display`, the label is taken from the target (section title, figure caption, table caption, document title …); a keyword `:display` such as [[principles|:short]] is carried through untouched for impls that want a compact or otherwise styled label
5. an unresolved `:ref` is a lint error, not a silent fallback

# Dogfooding
{:id :dogfooding}

This proposal is itself a medl document, and it deliberately *uses* every block it defines — the reference table under [[inlines]], the figure [[pipeline]], the blockquote and its attribution, the nested lists, and the math above are all live content, not transcriptions. Verifying that the spec still compiles to well-formed EDN — and that every `:ref` resolves — is the acceptance test for any change to the syntax: if [[about proposal]] stop resolving, the change is rejected.

# Open questions
{:id :open-questions}

- should `:code-block` allow a vector of strings for line-addressable highlighting, or stay single-string?
- do we need a dedicated `:footnote` block, or is `:ref` into a trailing notes section sufficient?
- should an inline EDN map (`{:a 1}`) ever be allowed as a child block, or stay attribute-only forever?
- do we permit reader metadata (`^{:id :x}`) as an alternative to inline maps?
