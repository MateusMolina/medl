# tree-sitter-medl

Portable Tree-sitter grammar for medl, for editors that highlight via
Tree-sitter (Neovim, Helix, Zed, Emacs).

> **VS Code does not use this.** VS Code highlights via the TextMate grammar in
> `editors/vscode/syntaxes/medl.tmLanguage.json`. This grammar is the
> editor-agnostic asset for the Tree-sitter ecosystem.

## Status

`tree-sitter generate` succeeds (conflict-free) and parses nested sections
correctly. Regenerate after editing the grammar:

```sh
cd tree-sitter-medl
npm install            # tree-sitter-cli
npm run generate       # tree-sitter generate
npm test               # tree-sitter test (add corpus/ cases first)
```

If `generate` reports conflicts, they'll be in the inline tokens — adjust the
`prec(...)` values, or move ambiguous constructs into an external scanner.

## Design

- **Sections nest by heading depth.** An `h1` section contains its `h2`…`h6`
  subsections and blocks, an `h2` section contains `h3`…`h6`, and so on. The
  heading levels are distinct `h1`…`h6` tokens (mutually exclusive by the run
  of `#`), so the nesting needs no external scanner. This is what makes a whole
  section foldable as a unit.
- Inline constructs (`**bold**`, `*italic*`, `~~strike~~`, `` `code` ``,
  `$math$`, `[[:ref]]`, `[text](url)`, `!(eval)`, `:keyword`, `;;` comments)
  are whole `token(...)`s, so the lexer disambiguates them and the grammar
  stays conflict-free.
- Finer block structure — EDN-island indentation children, precise
  list/table/blockquote parsing — would need an external scanner, as
  `tree-sitter-markdown` does.

## Queries

- `queries/highlights.scm` — maps nodes to standard capture names
  (`@markup.heading.N`, `@markup.bold`, `@markup.link`, `@function.macro` for
  `!(...)`, `@comment` for `;;`, …).
- `queries/folds.scm` — folds each `section1`…`section6` (heading + body +
  subsections) and `fenced_code` as a unit. This is what fixes section
  folding.
- `queries/indents.scm` — keeps headings at column zero and leaves fenced code
  un-reindented. (Source-level indentation of block children is a reader
  feature the shallow grammar does not model.)
