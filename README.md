# medl

Markdown, with EDN wherever Markdown runs out. A medl document compiles to
plain EDN: every block can carry an id, every `@id` is checked, and the whole
document is data you can query.

```medl
## Session tokens [#token-ttl]

A token expires after **30 minutes**; see @token-ttl from anywhere.
```

```clojure
[:doc [:sec [:h "Session tokens"] [:id :token-ttl]
       [:p "A token expires after " [:b "30 minutes"] "; see " [:ref :token-ttl] " from anywhere."]]]
```

## Use it

Each [release](https://github.com/MateusMolina/medl/releases) has the `medl`
command for Linux x64, macOS (arm64 and x64) and Windows x64, and the VS Code
extension with it inside. Nothing else needs installing.

- **The command line:** unpack `medl-<platform>.tar.gz` (`.zip` on Windows) onto
  your `PATH`. `medl parse doc.medl` prints the EDN, `medl analyze <folder>` the
  resolved documents of a folder, and `medl rename` and `medl remove` the edits
  that change them ([`spec/cli.medl`](spec/cli.medl)).
- **VS Code:** `code --install-extension medl-vscode-<platform>.vsix`:
  highlighting, diagnostics, navigation, completion, rename and equation previews.
- **Another editor:** start the language server as `medl lsp` over stdio,
  and highlight with the tree-sitter grammar in `tree-sitter-medl/`.
- **Clojure:** depend on a release tag with the Clojure CLI, then
  `(medl.parser/parse (slurp "doc.medl"))`; the parser and analysis are
  `.cljc`, so they also build for ClojureScript.

  ```clojure
  ;; deps.edn
  {:deps {io.github.MateusMolina/medl {:git/tag "v0.1.0" :git/sha "<the tag's commit>"}}}
  ```

From a checkout, [babashka](https://babashka.org) runs the same command as
`bb medl parse doc.medl`, and `bb native` builds `target/medl` with GraalVM.

## Layout

- `spec/` — the specification, written in medl: one document per component
- `workflow/` — how the specification, the corpus and the implementation stay in step
- `src/medl/` — the implementation
- `test/` — the conformance corpus (`test/corpus/`) and the implementation's own tests (`test/medl/`)
- `editors/vscode/` — the editor on VS Code, with its TextMate grammar
- `tree-sitter-medl/` — the tree-sitter grammar, for Neovim, Helix or Zed
- `tools/` — project tooling

See [CONTRIBUTING.md](CONTRIBUTING.md) to work on it.
