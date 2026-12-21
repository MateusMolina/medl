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

## Ways in

medl has one maintainer, who reviews every change to the contract and has
little time for anything else. So there are two ways in: work that a machine
can check, and work that starts as an issue the maintainer has accepted
([medl.dev/contributing](https://medl.dev/contributing.html#ways)). Any other
pull request from outside is closed automatically
(`.github/workflows/pr-gate.yml`), with a link back here.

- **Find a gap in the specification** (brainpower): an
  [issue](https://github.com/MateusMolina/medl/issues/new?template=spec-gap.md)
  with an input on which the specification is silent, or that two readings
  give two outputs for. An accepted gap gets the label `open for contribution`;
  then a pull request that links it (`Closes #123`) can follow.
- **Shape the method** (brainpower): write to contact@mmolina.me, or join
  #81.
- **Kill a mutant** (compute): `bb mutate --edn mutants.edn [file …]` reports
  the mutants no corpus case notices (`:reached`). Add a case to
  `test/corpus/` that kills one, and name each mutant on a line of its own in
  the pull request's description:
  `Mutant: {:file … :fn … :desc … :form … :nth …}`. CI runs
  `bb check-mutant-case`, which you can run first: the change touches
  `test/corpus/` only, removes or changes no case, and each mutant survives
  without it and dies with it. Cases that pass are reviewed in batches.
- **Fix a bug** (compute): add a corpus case that fails on `main` and names
  the requirement it shows broken, then change `src/` until it passes: at most
  40 changed lines, and no other files. CI runs `bb check-fix`, which you can
  run first: the new cases fail without the fix and pass with it, and no
  existing case changes. A larger fix, or one to `tools/`, starts as an issue.
- **Audit the corpus** (compute): run `bb trace` and `bb mutate`, or the
  `/audit` skill, and post what they find as an
  [issue](https://github.com/MateusMolina/medl/issues/new?template=audit.md).
- **Unfold**: not accepted from outside yet. An unfold is code, and no check
  can tell whether code does only what the tests ask, so every unfold would
  need a full review. Later, unfolds may open to contributors who have built
  trust through changes a machine can check.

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
