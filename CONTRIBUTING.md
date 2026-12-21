# Contributing to medl

medl is specified in medl. The requirements in `spec/` are the contract, and
[`workflow/workflow.medl`](workflow/workflow.medl) says how they, the conformance corpus
and the implementation stay in step.

## Setup

```sh
git config core.hooksPath .githooks     # optional: checks each commit's content before CI does
bb test                                 # the whole suite, one test per component
bb test-cljs                            # the corpus's inputs through the ClojureScript build (clojure CLI, node)
bb native                               # target/medl, the native command (GraalVM: GRAALVM_HOME or native-image on PATH)
MEDL_COMMAND=target/medl bb test-command  # the cli and lsp corpus against that command
```

CI runs the suite on every push. The Native workflow builds the command and the
VS Code extension on each platform and runs the cli and lsp corpus against each
binary; a tag `v*` publishes them as a GitHub Release.

## Changes

A change is a pull request. Its commits are drafts: their messages are free, and
it lands as one squashed commit. A maintainer merges every pull request, and what
it touches decides what that takes:

- `spec/`, `test/inspections.medl`, `escalations/` — the contract, a person's
  verdicts on it, and the questions put to people: a maintainer approves the pull
  request ([`CODEOWNERS`](.github/CODEOWNERS)).
- everything else — corpus, stamps, implementation, tooling, documentation — is
  checked by CI (`bb check-change` on the pull request), and lands once CI passes
  and a maintainer has read it.

GitHub enforces only that `main` takes no force-push and cannot be deleted. The
rest of this page is how the work is done here, not rules a tool imposes.

The usual changes have names, used in titles by convention and checked by
nothing: a spec change, an unfold (corpus, implementation and stamps brought
into line with the specification), a fix (a requirement restored, with a case
that failed before), a test change, a refactor, a workflow change, a docs change.
A pull request that changes or removes a case without touching `spec/` names the
case, the requirement it satisfies, and the output each gives.

`bb open` lists the requirements waiting for an unfold, `bb trace` those no case
covers, and `bb mutate` what the corpus misses. Questions and escalations are
GitHub issues.

## License

By contributing, you agree that your contributions are licensed under the
[Apache License 2.0](LICENSE).
