# medl

medl is specified in medl. The requirements in `spec/` are the contract; read `workflow/workflow.medl` and `workflow.edn` before making changes.

## Layout

- `spec/` — specification documents (`:spec` area)
- `test/corpus/` — implementation-independent conformance corpus (`:test` area)
- `test/inspections.medl` — human inspections for requirements no test can check (`:inspection` area)
- `src/medl/`, `test/medl/`, `editors/`, `tree-sitter-medl/` — implementation and implementation tests (`:impl` area)
- `.agents/skills/` — workflow skills (`unfold`, `fix`, `spec`, `triage`, `audit`, `exhaust`; all tooling, in no area)
- `tools/` — project tooling (mutation testing, etc.)

## Commands

```sh
bb test               # full test suite
bb test-cljs          # conformance corpus through the ClojureScript build (clojure + node)
bb impl-test          # implementation tests for touched parts of :impl
bb open               # requirements waiting for an unfold
bb trace              # traceability and specification lint
bb check-staged       # pre-commit content checks on staged drafts
bb check-change       # change-level gate (PR or commit range --base/--head)
bb check-merge-result # merge-queue gate against --base <rev>
bb check-complete     # workspace completeness gate (trace + open)
bb stamp              # update working-tree EDN stamps (test/state/**/*.edn)
bb mutate             # mutation testing against the conformance corpus
bb medl <args>        # medl CLI (parse, analyze, rename, remove, lsp)
```

## Workflow rules

- No change declares a kind; the areas a change touches (`workflow.edn`) decide which checks run (`bb check-change` on pull requests, `.githooks/pre-commit` / `bb check-staged` on staged drafts) and whose approval it needs (`.github/CODEOWNERS`, `@workflow/approval`).
- Commit messages and pull request titles are free; use the workflow vocabulary as a convention (`spec(cli): …`, `unfold(cli): …`, `fix(cli): …`, `test(cli): …`, `refactor(cli): …`, `workflow(…): …`, `docs: …`) without expecting any check to enforce it.
- Changes touching `spec/`, `test/inspections.medl` or `escalations/` require an owner's approval before landing (on a pull request, or from the person before committing to `main`).
- Include a `Co-Authored-By:` trailer on agent commits.
- Never bypass hooks with `--no-verify`.
- Use the matching skill in `.agents/skills/` for workflow tasks: `spec`, `unfold`, `fix`, `triage`, `audit`, `exhaust`.
