# medl

**Markdown you write in EDN.** medl is a markdown notation expressed in [EDN](https://github.com/edn-format/edn): write the Markdown you already know, drop to EDN exactly where Markdown runs out, and get a document that is *data* — every block referentiable, analyzable with plain Clojure, and renderable.

One shape, no special cases: every block is `[tag attrs? & children]`. Any block takes an `:id`; `@id` references it (and `@file/id` references across documents). An unresolved reference is a lint error, not a plausible-looking invention.

```medl
## Session tokens
{:id :token-ttl}

A token expires after **30 minutes**, referenced from @token-ttl anywhere.
```

There are two ways in, depending on whether you write Clojure.

## If you don't write Clojure — install and go

You get a better Markdown: working cross-references, an outline, folding, and live diagnostics — edited in VS Code, never writing a paren.

1. Install [babashka](https://babashka.org) (`bb`) — the only prerequisite.
2. Install the VS Code extension (`editors/vscode`). It starts the language server: goto-definition, find-references, hover, outline, rename, and diagnostics across your documents.
Local `!(…)` evaluation in the editor is on the [roadmap](spec/roadmap.medl).

## If you write Clojure — slurp the EDN

A compiled medl document is plain EDN, so you can query it, assert on it, diff two revisions, and fail CI on a dangling reference.

```clojure
(require '[medl.parser :as p] '[medl.analyze :as a])

(p/parse (slurp "doc.medl"))          ; => the EDN block tree
(a/index "file:///doc.medl" src)      ; => definitions, references, diagnostics, symbols
```

`medl.analyze` already does definitions, references, rename, and diagnostics; `medl.render` runs the passes a render backend shares (no backend ships yet); `medl.eval` runs `!(…)` cells in a sandboxed SCI context. See [`spec/`](spec/) for the specifications, which are themselves written in medl.

## Status

See [`spec/roadmap.medl`](spec/roadmap.medl) for the authoritative capability list. In short: the parser, analyzer, language server, `@…` references, tree-sitter grammar, and the `medl` CLI are shipped; the SCI eval pass is experimental; render backends, a reference renderer among them, and an LSP-integrated eval provider may come later.

## Repository layout

- `spec/` — the specification, written in medl: one document per component (`block`, `parser`, `analysis`, `query`, `eval`, `cli`, `lsp`, `highlight`, `editor`) and the `workflow` that keeps the rest in step
- `src/medl/` — the Clojure implementation: `parser`, `analyze`, `query`, `eval`, `cli`, `lsp`, and `workflow` (the workflow's checks)
- `test/` — what checks the project: the conformance corpus, implementation-independent data, and this implementation's own tests (`test/medl/`, the corpus runner among them)
- `editors/vscode/` — the editor on VS Code. Its highlighter, the TextMate grammar, lives inside it (`syntaxes/`), since VS Code loads a grammar only from its extension's folder
- `tree-sitter-medl/` — the tree-sitter grammar and its queries, a highlighter for editors on Neovim, Helix or Zed, kept at the place and under the name they are pointed at
- `tools/` — project tooling, such as `bb mutate`

Another editor starts the language server on stdio with `bb -cp <repo>/src -m medl.lsp`, or `bb lsp` from the repository.

## Development

```sh
bb test                                 # run the test suite
bb medl parse spec/parser.medl          # print the compiled EDN tree
```
