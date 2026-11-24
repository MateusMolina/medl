# medl

Markdown, with EDN wherever Markdown runs out. A medl document compiles to
plain EDN: every block can carry an id, every `@id` is checked, and the whole
document is data you can query.

```medl
## Session tokens {#token-ttl}

A token expires after **30 minutes**; see @token-ttl from anywhere.
```

```clojure
[:doc [:sec [:h "Session tokens"] [:id :token-ttl]
       [:p "A token expires after " [:b "30 minutes"] "; see " [:ref :token-ttl] " from anywhere."]]]
```

## Use it

You need [babashka](https://babashka.org) (`bb`).

- **VS Code:** install the extension in `editors/vscode` (see its README):
  highlighting, diagnostics, navigation, completion, rename and equation previews.
- **Another editor:** start the language server with `bb -cp <repo>/src -m medl.lsp`,
  and highlight with the tree-sitter grammar in `tree-sitter-medl/`.
- **The command line:** `bb medl parse doc.medl` prints the EDN.
- **Clojure:** `(medl.parser/parse (slurp "doc.medl"))`.

## Layout

- `spec/` — the specification, written in medl: one document per component, and `workflow.medl`
- `src/medl/` — the implementation
- `test/` — the conformance corpus (`test/corpus/`) and the implementation's own tests (`test/medl/`)
- `editors/vscode/` — the editor on VS Code, with its TextMate grammar
- `tree-sitter-medl/` — the tree-sitter grammar, for Neovim, Helix or Zed
- `tools/` — project tooling

See [CONTRIBUTING.md](CONTRIBUTING.md) to work on it.
