# medl for VS Code

Attaches the medl language server to `.medl` files: goto definition, find
references, hover, document symbols, completion, diagnostics, and rename —
including across documents.

The client also renders an **equation preview on hover**: hovering a `$...$`
inline span or a `$$...$$` display block shows the typeset formula. Rendering
happens locally in the extension host (MathJax → SVG, theme-aware) — no
network, no webview; the babashka server is not involved.

## Prerequisites

- [babashka](https://babashka.org) (`bb`) on `PATH`.
- Node.js + npm (to fetch the client dependency).
- VS Code 1.82+.

## Run it

```sh
cd editors/vscode
npm install           # pulls vscode-languageclient + mathjax (equation hover)
code .                # open this folder in VS Code, then press F5 (Run Extension)
```

`F5` launches an Extension Development Host. Open a `.medl` file there and the
server starts.

The client runs `bb` directly — `bb --classpath <src> -m medl.lsp` over stdio
— so there is no shell wrapper, and it behaves the same on Windows, macOS and
Linux.

When running from the repo, the server source is found automatically at
`../../src`. Two optional settings (Settings → search "medl", or
`settings.json`):

```json
{
  "medl.server.bb": "C:\\Users\\me\\scoop\\shims\\bb.exe",
  "medl.server.classpath": "C:\\path\\to\\medl\\src"
}
```

- `medl.server.bb` — path to babashka; empty means `bb` (`bb.exe` on Windows) on `PATH`.
- `medl.server.classpath` — path to the server `src/`; empty means the bundled `src/`, falling back to `../../src` in the repo.

### Windows

Install babashka so `bb.exe` is on `PATH` (`scoop install babashka` or
`winget install babashka.babashka`), then reload VS Code. No wrapper script and
no `medl.server.*` settings are needed if `bb.exe` is on `PATH` and you opened
the repo folder.

## Package & install permanently (optional)

```sh
npm install -g @vscode/vsce
vsce package                       # runs copy-src.js to bundle ../../src, then builds medl-0.1.0.vsix
code --install-extension medl-0.1.0.vsix
```

A packaged VSIX bundles the server `src/`, so an installed extension needs only
`bb` on `PATH` — no repo clone.

## Which version runs

The status bar shows `medl <commit>`, and **medl: Show Version** says where it
comes from: the commit packaging wrote to `build.json`, or, running from the
repository, its HEAD, with `+dirty` when the extension or the server source has
uncommitted changes. A window keeps the code it loaded: reload it after
pulling. The manifest's version stays `0.1.0`, as VS Code needs a fixed semver.

## Syntax highlighting

A TextMate grammar (`syntaxes/medl.tmLanguage.json`) ships with the extension
and is what VS Code uses to highlight `.medl` files. It is a highlighter as
`spec/highlight.medl` specifies: each character takes the class of the part the
parser reads it as (markers, heads, emphasis, code, math, links, evals,
comments, references, ids, tags, properties, strings, EDN data, escapes), and
`syntaxes/classes.json` maps its scopes to those classes. The grammar is built
by `syntaxes/build-grammar.py`: edit the rules there and run it. The
conformance corpus checks it, and the tree-sitter grammar in
`tree-sitter-medl/`, against the same cases (`test/corpus/highlight-*`).

## Notes

- Open the folder containing your `.medl` files (e.g. the medl repo) so the
  server can index multiple buffers and resolve cross-document references.
