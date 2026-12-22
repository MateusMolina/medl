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

CI runs the suite on every pull request. The Native workflow builds the command and the
VS Code extension on each platform and runs the cli and lsp corpus against each
binary; a tag `v*` publishes them as a GitHub Release.

## Ways in

Maintainers have little time to review, so a pull request from outside is
either one a machine can check, or one that starts from an accepted issue. Any
other is closed automatically (`.github/workflows/pr-gate.yml`) with a link
back here.

| You bring | What to do | Checked by |
|---|---|---|
| a gap in the specification | open an [issue](https://github.com/MateusMolina/medl/issues/new?template=spec-gap.md) with an input it does not settle; once labelled `open for contribution`, a pull request with `Closes #123` can follow | a maintainer |
| a case that kills a mutant | find a survivor with `bb mutate --edn mutants.edn [file …]`, add a case to `test/corpus/`, and put `Mutant: {:file … :fn … :desc … :form … :nth …}` on a line of the pull request's description, so CI knows which one to run | `bb check-mutant-case` |
| a small bug fix | add a case that fails on `main`, then change at most 40 lines of `src/`, and nothing else | `bb check-fix` |
| an audit | run `bb trace` and `bb mutate`, or the `/audit` skill, and post an [issue](https://github.com/MateusMolina/medl/issues/new?template=audit.md) | - |
| anything larger | open an issue first | - |

Unfolds from outside are not open yet: no check can tell whether code does only
what the tests ask. [medl.dev/contributing](https://medl.dev/contributing.html)
explains each way with examples.

## How a change lands

Work on a branch and open a pull request. Titles, descriptions and commit
messages are free, except for the `Mutant:` line above.

1. **CI** runs the tests, and the workflow's checks on the result of merging the
   pull request. Its summary lists every existing case the change alters.
2. **A maintainer** reviews and merges it. Changes to `spec/`,
   `test/inspections.medl` and `escalations/` get the closest look: they are the
   contract, and no check can judge them.

`bb open` lists the requirements waiting to be implemented, and `bb trace` those
nothing checks. A question the specification does not answer is recorded in
`escalations/`; an issue may discuss it.

Working with an agent? [`AGENTS.md`](AGENTS.md) tells it which skill to use.

## License

By contributing, you agree that your contributions are licensed under the
[Apache License 2.0](LICENSE).
