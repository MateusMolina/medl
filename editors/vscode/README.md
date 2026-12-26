# medl for VS Code

[medl](https://medl.dev) is a specification language for people and agents:
write almost like markdown and extend it when you need it. This extension
supports `.medl` files in VS Code.

> **Note:** medl is young: expect its syntax and specification to change a lot until
> version 1.0. A new version may require changes to your documents.

It gives you:

- **Highlighting** of everything the parser reads.
- **Diagnostics**, such as a reference that resolves to nothing.
- **Navigation**: go to definition, find references, hover and document symbols,
  across the documents of the folder.
- **Completion** of references as you type `@`.
- **Rename** of an id together with every reference to it.
- **Equation previews**: hover a `$...$` or `$$...$$` to see it typeset. It is
  rendered on your machine, with no network access.

## Install

Install **medl** from the Extensions view, or run:

```sh
code --install-extension medl.medl
```

It runs on Linux x64, macOS (arm64 and x64) and Windows x64, and nothing else
needs installing: the `medl` command that does the work is inside.

Open the folder that holds your `.medl` files, not a single file, so that
references between documents resolve.

## Settings

| Setting | What it does |
|---|---|
| `medl.completion.refStyle` | What `@` completion inserts for an id in another document: the shortest reference that resolves (`shortest`, the default) or always `doc/id` (`qualified`). |
| `medl.hover.block` | Hovering the tag of a block written as a bracket shows the EDN it compiles to. Off by default. |
| `medl.server.path` | The `medl` command to run instead of the one inside the extension. |

Reload the window after changing the first two.

## More

- [medl.dev](https://medl.dev): an introduction and a live editor
- [Report a problem](https://github.com/MateusMolina/medl/issues): include what
  **medl: Show Version** says
- [Work on the extension](https://github.com/MateusMolina/medl/blob/main/editors/vscode/DEVELOPMENT.md)
