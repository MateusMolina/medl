# medl

**Markdown you write in EDN.** medl is a markdown notation expressed in [EDN](https://github.com/edn-format/edn): write the Markdown you already know, drop to EDN exactly where Markdown runs out, and get a document that is *data* — every block referentiable, analyzable with plain Clojure, and renderable.

One shape, no special cases: every block is `[tag attrs? & children]`. Any block takes an `:id`; `@[:id]` references it (and `@[:file/id]` references across documents). An unresolved reference is a lint error, not a plausible-looking invention.

```medl
## Session tokens
{:id :token-ttl}

A token expires after **30 minutes**, referenced from @[:token-ttl] anywhere.
```

There are two ways in, depending on whether you write Clojure.

## If you don't write Clojure — install and go

You get a better Markdown: working cross-references, an outline, folding, live diagnostics, and an HTML render — edited in VS Code, never writing a paren.

1. Install [babashka](https://babashka.org) (`bb`) — the only prerequisite.
2. Install the VS Code extension (`editors/vscode`). It starts the language server: goto-definition, find-references, hover, outline, rename, and diagnostics across your documents.
3. Render to HTML when you want output:

   ```sh
   bb medl render doc.medl --to html      # writes doc.html
   ```

Local `!(…)` evaluation in the editor is on the [roadmap](spec/roadmap.medl).

## If you write Clojure — slurp the EDN

A compiled medl document is plain EDN, so you can query it, assert on it, diff two revisions, and fail CI on a dangling reference.

```clojure
(require '[medl.parser :as p] '[medl.analyze :as a])

(p/parse (slurp "doc.medl"))          ; => the EDN block tree
(a/index "file:///doc.medl" src)      ; => definitions, references, diagnostics, symbols
```

`medl.analyze` already does definitions, references, rename, and diagnostics; `medl.render` folds a tree to HTML; `medl.eval` runs `!(…)` cells in a sandboxed SCI context. See [`spec/`](spec/) for the specifications, which are themselves written in medl.

## Status

See [`spec/roadmap.medl`](spec/roadmap.medl) for the authoritative capability list. In short: the parser, analyzer, language server, `@[…]` references, tree-sitter grammar, and the `medl` CLI are shipped; the HTML render backend and the SCI eval pass are experimental; additional render backends and an LSP-integrated eval provider are planned.

## Repository layout

- `src/medl/` — `parser`, `analyze`, `lsp`, `eval`, `render`, `cli` (core is `parser` + `analyze` + `lsp` + the CLI dispatch; renderers are downstream backends)
- `spec/` — the specifications (`proposal.medl`, `lsp.medl`, `render.medl`, `roadmap.medl`, `landing.medl`), all written in medl
- `editors/vscode/` — the VS Code extension
- `tree-sitter-medl/` — grammar and queries for Neovim/Helix/Zed/Emacs
- `site/` — the landing page

## Development

```sh
bb test                                 # run the test suite
bb medl parse spec/proposal.medl        # print the compiled EDN tree
bb medl render spec/proposal.medl       # render to spec/proposal.html
```
