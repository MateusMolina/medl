# Developing medl for VS Code

How to run, package and change the extension. [README.md](README.md) is its page
on the Marketplace, written for its users.

## Develop it

Needs [babashka](https://babashka.org) (`bb`) on `PATH`, Node.js + npm, and
VS Code 1.82+.

```sh
cd editors/vscode
npm install           # pulls vscode-languageclient + mathjax (equation hover)
code .                # open this folder in VS Code, then press F5 (Run Extension)
```

`F5` launches an Extension Development Host. Open a `.medl` file there and the
server starts.

Running from the repo, the client runs the live server source with babashka
— `bb --classpath ../../src -m medl.lsp` over stdio, no shell wrapper — so a
change to `src/` takes effect on a window reload. Two optional settings
(Settings → search "medl", or `settings.json`):

```json
{
  "medl.server.bb": "C:\\Users\\me\\scoop\\shims\\bb.exe",
  "medl.server.classpath": "C:\\path\\to\\medl\\src"
}
```

- `medl.server.bb` — path to babashka; empty means `bb` (`bb.exe` on Windows) on `PATH`.
- `medl.server.classpath` — path to the server `src/`; empty means `../../src` in the repo.

Either setting makes an installed extension run babashka too.

### Developing on Windows

Install babashka so `bb.exe` is on `PATH` (`scoop install babashka` or
`winget install babashka.babashka`), then reload VS Code. No wrapper script and
no `medl.server.*` settings are needed if `bb.exe` is on `PATH` and you opened
the repo folder.

## Package it

The Native workflow packages one VSIX per platform. By hand, put the native
command (`bb native` builds `target/medl`) in `bin/` and name the platform:

```sh
mkdir -p bin && cp ../../target/medl bin/
npx @vscode/vsce package --target darwin-arm64   # runs prepublish.js: LICENSE, NOTICE, build.json
```

Without `bin/` and `--target`, the package starts `medl` from `PATH`.

## Which version runs

The status bar shows `medl <commit>`, and **medl: Show Version** says where it
comes from: the commit packaging wrote to `build.json`, or, running from the
repository, its HEAD, with `+dirty` when the extension or the server source has
uncommitted changes. A window keeps the code it loaded: reload it after
pulling. A release's packages take their version from its tag (`v1.2.3` gives
`1.2.3`); the one in `package.json` is only for other builds.

## Syntax highlighting

A TextMate grammar (`syntaxes/medl.tmLanguage.json`) ships with the extension
and is what VS Code uses to highlight `.medl` files. It is a highlighter as
`spec/highlight.medl` specifies: each character takes the class of the part the
parser reads it as (markers, heads, emphasis, code, math, links,
comments, references, ids, tags, properties, strings, EDN data, escapes), and
`syntaxes/classes.json` maps its scopes to those classes. The grammar is built
by `syntaxes/build-grammar.py`: edit the rules there and run it. The
conformance corpus checks it, and the tree-sitter grammar in
`tree-sitter-medl/`, against the same cases (`test/corpus/highlight-*`).
