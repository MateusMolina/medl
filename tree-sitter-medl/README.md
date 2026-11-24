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

- **Lines, not paragraphs.** A line's marker (`#`, `-`, `1.`, `>`, `|`, a
  fence, a bracketed block) is a token valid only at the start of a line;
  lines are not joined into paragraphs, lists or tables, since highlighting
  needs only the marker. A span or a bracketed block may still run over
  several lines.
- **Held lines.** A fence, and a line that starts with a block, hold the
  lines below them that write their children (`held_block`): the more
  indented lines, blank lines between them included, and the attached lines
  right after them at their indentation, which then take the block's class.
- **An external scanner for the line structure.** `src/scanner.c` compares
  indentations, which a grammar cannot: it says where a held block starts,
  which lines it holds and where it ends, and where a head's line goes on with
  only attachments and a comment (`_head_end`). Its tokens are zero-width, so
  the grammar's own tokens still read the text, and each decides something
  the parser would otherwise have to try both ways.
- **Tokens for the rest.** Whitespace and line breaks are tokens, so an
  emphasis span can neither start nor end with whitespace. A word swallows its
  intraword underscores and a glued `@`, and a word followed by `_` is its own
  token, so an underscore after a letter can close a span but never open one.
- **The span wins.** Where a delimiter could open a span or stay text, both
  readings are kept (`conflicts`) and dynamic precedence picks the span, as the
  parser opens a span whenever it can close it; an attachment glued to an
  inline block stays with it.

## Queries

- `queries/highlights.scm` — standard capture names (`@markup.heading`,
  `@markup.strong`, `@markup.link`, `@tag`, `@label`, …); `classes.json` maps
  them to the classes. Of two captures of one range the later pattern wins, so
  outer parts come first.
- `queries/folds.scm` — fences and bracketed blocks fold. Sections no longer
  nest in the tree; the language server folds them.
- `queries/indents.scm` — leaves a fence's contents unindented.
