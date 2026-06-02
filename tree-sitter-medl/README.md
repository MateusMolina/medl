# tree-sitter-medl

Portable Tree-sitter grammar for medl, for editors that highlight via
Tree-sitter (Neovim, Helix, Zed, Emacs).

> **VS Code does not use this.** VS Code highlights via the TextMate grammar in
> `editors/vscode/syntaxes/medl.tmLanguage.json`. This grammar is the
> editor-agnostic asset for the Tree-sitter ecosystem.

## Status

Written but **not yet validated locally** (no `tree-sitter` CLI / network in
the authoring environment). Generate and test it before relying on it:

```sh
cd tree-sitter-medl
npm install            # tree-sitter-cli
npm run generate       # tree-sitter generate
npm test               # tree-sitter test (add corpus/ cases first)
```

If `generate` reports conflicts, they'll be in the inline tokens — adjust the
`prec(...)` values, or move ambiguous constructs into an external scanner.

## Design

- Inline constructs (`**bold**`, `*italic*`, `~~strike~~`, `` `code` ``,
  `$math$`, `[[ref]]`, `[text](url)`, `!(eval)`, `:keyword`) are whole
  `token(...)`s, so the lexer disambiguates them and the grammar stays
  conflict-free.
- Block structure is shallow: `heading`, `fenced_code`, and inline runs.
  Precise list/table/blockquote parsing would need an external scanner, as
  `tree-sitter-markdown` does.

## Highlights

`queries/highlights.scm` maps nodes to standard capture names
(`@markup.bold`, `@markup.link`, `@function.macro` for `!(...)`, …).
