# medl for VS Code

Attaches the medl language server to `.medl` files: goto definition, find
references, hover, document symbols, completion, diagnostics, and rename —
including across documents.

## Prerequisites

- [babashka](https://babashka.org) (`bb`) on `PATH`.
- Node.js + npm (to fetch the client dependency).
- VS Code 1.82+.

## Run it

```sh
cd editors/vscode
npm install           # pulls vscode-languageclient
code .                # open this folder in VS Code, then press F5 (Run Extension)
```

`F5` launches an Extension Development Host. Open a `.medl` file there and the
server starts.

Set the server path (Settings → search "medl", or `settings.json`):

```json
{
  "medl.server.path": "/home/mmolina/medl/bin/medl-lsp"
}
```

`bin/medl-lsp` resolves the repo's `src/` from its own location, so it works
regardless of which folder you open.

## Package & install permanently (optional)

```sh
npm install -g @vscode/vsce
vsce package                       # produces medl-0.1.0.vsix
code --install-extension medl-0.1.0.vsix
```

## Syntax highlighting

A TextMate grammar (`syntaxes/medl.tmLanguage.json`) ships with the extension
and is what VS Code uses to highlight `.medl` files — headings, `**bold**` /
`*italic*` / `~~strike~~`, `` `code` `` and `$math$`, `[[references]]`,
`[links](url)`, `!(eval)`, and EDN `:keywords`. (VS Code highlights via
TextMate, not Tree-sitter; the portable Tree-sitter grammar lives in
`tree-sitter-medl/` for other editors.)

## Notes

- Open the folder containing your `.medl` files (e.g. the medl repo) so the
  server can index multiple buffers and resolve cross-document references.
