# Contributing to medl

Thanks for your interest in medl. This is a small, spec-driven project; the
workflow is deliberately lightweight.

## The specification workflow

medl is specified in medl: the requirements in `spec/*.medl` are the contract,
and [`spec/workflow.medl`](spec/workflow.medl) says how they, the conformance
corpus and the implementation stay in step. A person approves a requirement by
committing it (`spec(…)`); a `deflate(…)` then brings tests and code into line,
and a `fix(…)` names the requirement it restores. Open questions, decisions and
escalations are GitHub issues.

If you are proposing a change to the language or tooling, open an issue first.
Bug fixes and docs can go straight to a PR.

## Building and testing

The only prerequisite is [babashka](https://babashka.org) (`bb`) on your PATH.

```sh
bb test                                 # run the full test suite
bb medl parse spec/proposal.medl        # print the compiled EDN tree
bb medl render spec/proposal.medl       # render to spec/proposal.html
```

The specs are themselves medl documents and are **dogfooded**: the conformance
corpus under `test/golden` checks the implementation against their requirements
(`bb trace` lists the requirements no case covers yet). `bb mutate [--since
<rev>]` mutates the implementation and lists the mutants no case notices, each
with the requirements of the cases that reach it: a report, not a gate. When you change a
spec, confirm every `@…` reference still resolves (an unresolved reference is a
lint error, surfaced by the language server and the analyzer).

## Before you open a PR

- `bb test` is green.
- New behaviour has a test in `test/medl/`.
- Any spec change keeps the dogfooding test passing (regenerated golden, all
  references resolve).

## License

By contributing, you agree that your contributions are licensed under the
[Apache License 2.0](LICENSE), the license of this project (inbound = outbound).
