# Contributing to medl

medl is specified in medl. The requirements in `spec/` are the contract, and
[`workflow/workflow.medl`](workflow/workflow.medl) says how they, the conformance corpus
and the implementation stay in step.

## Setup

```sh
git config core.hooksPath .githooks     # the hook checks every commit's kind
bb test                                 # the whole suite, one test per component
bb test-cljs                            # the corpus's inputs through the ClojureScript build (clojure CLI, node)
bb native                               # target/medl, the native command (GraalVM: GRAALVM_HOME or native-image on PATH)
MEDL_COMMAND=target/medl bb test-command  # the cli and lsp corpus against that command
```

CI runs the suite on every push. The Native workflow builds the command and the
VS Code extension on each platform and runs the cli and lsp corpus against each
binary; a tag `v*` publishes them as a GitHub Release.

## Changes

Every commit declares one kind, which fixes the files it may touch:

- `spec`, `inspect` — a person writes and commits them; committing is the approval.
- `unfold` — brings the corpus and the implementation into line with the specification.
- `fix` — restores a requirement, with a case that failed before.
- `test`, `refactor`, `workflow`, `docs` — cases only, implementation only, the workflow, tooling and skills, documentation (`README.md`, `CONTRIBUTING.md`, `docs/`).

`bb open` lists the requirements waiting for an unfold, `bb trace` those no case
covers, and `bb mutate` what the corpus misses. Questions and escalations are
GitHub issues.

## License

By contributing, you agree that your contributions are licensed under the
[Apache License 2.0](LICENSE).
