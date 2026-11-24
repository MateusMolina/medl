# Contributing to medl

medl is specified in medl. The requirements in `spec/` are the contract, and
[`spec/workflow.medl`](spec/workflow.medl) says how they, the conformance corpus
and the implementation stay in step.

## Setup

```sh
git config core.hooksPath .githooks     # the hook checks every commit's kind
bb test                                 # the whole suite, one test per component
```

## Changes

Every commit declares one kind, which fixes the files it may touch:

- `spec`, `inspect` — a person writes and commits them; committing is the approval.
- `deflate` — brings the corpus and the implementation into line with the specification.
- `fix` — restores a requirement, with a case that failed before.
- `test`, `refactor`, `tool`, `chore` — cases only, implementation only, tooling, renames.

`bb open` lists the requirements waiting for a deflate, `bb trace` those no case
covers, and `bb mutate` what the corpus misses. Questions and escalations are
GitHub issues.

## License

By contributing, you agree that your contributions are licensed under the
[Apache License 2.0](LICENSE).
