# medl

A specification language for people and agents: write almost like markdown and
extend it when you need it.

> [!NOTE]
> medl is young: expect its syntax and specification to change a lot until
> version 1.0. A new version may require changes to your documents.

**Everything is a block.** A block is a vector: a keyword, its tag, then its
children. That is plain [EDN](https://github.com/edn-format/edn), Clojure's data
notation, so any EDN reader can read what medl compiles to. Headings, lists and
emphasis are shorthand for blocks: these two lines compile to the same one.

```medl
A token lasts **30 minutes**.

[:p "A token lasts " [:b "30 minutes"] "."]
```

```clojure
[:doc [:p "A token lasts " [:b "30 minutes"] "."] [:p "A token lasts " [:b "30 minutes"] "."]]
```

**One vocabulary for people and agents.** Agents drift: one writes _token_,
another _session key_. In medl you define a concept once, with an id, and point
at it with `@id` from any document of the folder. medl reports the references
that name nothing. It checks references, not plain words: a term written without
`@` can still drift.

```medl
;; glossary.medl
[:def::token] Token
    A signed value that names a session.

;; api.medl
Every request carries a @token.
A @session-key expires after 30 minutes.
```

```clojure
;; medl analyze . — api.medl
[:doc [:path "api.medl"]
 [:p "Every request carries a " [:ref :token [:resolved "glossary.medl" :token]]
     ".\nA " [:ref :session-key [:report :error :unresolved]] " expires after 30 minutes."]]
```

More use cases, a step-by-step introduction and a live editor are on
[medl.dev](https://medl.dev).

## Use it

For Linux x64, macOS (arm64 and x64) and Windows x64:

- **VS Code:** install
  [medl](https://marketplace.visualstudio.com/items?itemName=medl.medl) from the
  Marketplace, or run `code --install-extension medl.medl`. It includes the
  `medl` command it needs.
- **The command line:** download `medl-<platform>` from the
  [latest release](https://github.com/MateusMolina/medl/releases/latest) and
  unpack it onto your `PATH`. `medl parse doc.medl` prints a document as EDN, and
  `medl analyze <folder>` a folder's documents with what each reference points
  at. [`spec/cli.medl`](spec/cli.medl) has the rest.
  If macOS blocks the command, which Apple has not notarized, run
  `xattr -d com.apple.quarantine medl` once.
- **Another editor:** start the language server as `medl lsp` over stdio,
  and highlight with the tree-sitter grammar in `tree-sitter-medl/`.
- **Clojure:** depend on a release tag with the Clojure CLI, then
  `(medl.parser/parse (slurp "doc.medl"))`; the parser and analysis are
  `.cljc`, so they also build for ClojureScript.

  ```clojure
  ;; deps.edn
  {:deps {io.github.MateusMolina/medl {:git/tag "v0.1.0" :git/sha "fca5fe14bf9e5e09302d5def115e14b055152b7c"}}}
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
- `docs/` — the website, [medl.dev](https://medl.dev), written in medl and rendered by `bb site`
- `tools/` — project tooling

See [CONTRIBUTING.md](CONTRIBUTING.md) to work on it.
