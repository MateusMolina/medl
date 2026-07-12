# Contributing to medl

Thanks for your interest in medl. This is a small, spec-driven project; the
workflow is deliberately lightweight.

## The discussion-first workflow

medl is designed in the open, in medl. Design decisions live in
[`spec/disc/`](spec/disc/) — each `discNNN.medl` is a discussion log of issues,
comments, and the tasks they produce. The process at the top of each file is:

- Raise issues and answer existing ones directly in the discussion file.
- Stage concrete work under the file's `Tasks` section — nothing is implemented
  until the tasks are agreed and a "perform tasks" round happens.
- Close a settled issue by adding `:status :closed` to its attribute map.

If you are proposing a change to the language or tooling, open (or continue) a
discussion there first. Bug fixes and docs can go straight to a PR.

## Building and testing

The only prerequisite is [babashka](https://babashka.org) (`bb`) on your PATH.

```sh
bb test                                 # run the full test suite
bb medl parse spec/proposal.medl        # print the compiled EDN tree
bb medl render spec/proposal.medl       # render to spec/proposal.html
```

The specs are themselves medl documents and are **dogfooded**: the parser test
compiles `spec/proposal.medl` and compares it against the golden
`spec/proposal.clj`. If you change `spec/proposal.medl`, regenerate the golden:

```sh
bb medl parse spec/proposal.medl > spec/proposal.clj
```

and confirm every `@…` reference still resolves (an unresolved reference is a
lint error, surfaced by the language server and the analyzer).

## Before you open a PR

- `bb test` is green.
- New behaviour has a test in `test/medl/`.
- Any spec change keeps the dogfooding test passing (regenerated golden, all
  references resolve).

## License

By contributing, you agree that your contributions are licensed under the
[Apache License 2.0](LICENSE), the license of this project (inbound = outbound).
