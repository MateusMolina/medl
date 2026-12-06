# tree-sitter-medl

Portable Tree-sitter grammar for medl, for editors that highlight via
Tree-sitter (Neovim, Helix, Zed, Emacs).

> **VS Code does not use this.** VS Code highlights via the TextMate grammar in
> `editors/vscode/syntaxes/medl.tmLanguage.json`. This grammar is the
> editor-agnostic asset for the Tree-sitter ecosystem.

## Status

A highlighter as `spec/highlight.medl` specifies: every part the parser reads
that `@highlight/classes` gives a class is a node, nested as the parts nest;
`queries/highlights.scm` captures each and `queries/classes.json` maps the
captures to the classes. The conformance corpus checks it against the same
cases as the VS Code grammar (`test/corpus/highlight-*`, run by `bb test`).

```sh
cd tree-sitter-medl
tree-sitter generate              # after editing grammar.js
tree-sitter build --wasm .        # tree-sitter-medl.wasm, for web-based editors
```

## Design

- **Lines, not paragraphs.** A line's marker (`#`, `-`, `1.`, a fence, a
  bracketed block) is a token valid only at the start of a line; lines are not
  joined into paragraphs or lists, since highlighting needs only the marker. A
  span or a bracketed block may still run over several lines.
- **Held lines.** A fence, and a line that starts with a block, hold the more
  indented lines below them that write their children (`held_block`), blank
  lines between them included, which then take the block's class.
- **An external scanner for the line structure.** `src/scanner.c` compares
  indentations, which a grammar cannot: it says where a held block starts,
  which lines it holds and where it ends, whether a line continues an earlier
  prose text (`_text_nl`), and pairs fixed emphasis delimiters (`**`, `_`, `~~`)
  and code/math spans.
- **Tokens for the rest.** Whitespace and line breaks are tokens, so an
  emphasis span can neither start nor end with whitespace. A word swallows its
  intraword underscores and a glued `@`.
- **Glued brackets stay together.** Where a bracket could stay glued to an
  inline block or stand on its own, both readings are kept (`conflicts`) and
  dynamic precedence keeps the full glued chain with the inline block.

## Queries

- `queries/highlights.scm` — standard capture names (`@markup.heading`,
  `@markup.strong`, `@markup.link`, `@tag`, `@label`, …); `classes.json` maps
  them to the classes. Of two captures of one range the later pattern wins, so
  outer parts come first.
- `queries/folds.scm` — fences and bracketed blocks fold. Sections no longer
  nest in the tree; the language server folds them.
- `queries/indents.scm` — leaves a fence's contents unindented.
