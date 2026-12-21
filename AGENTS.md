# medl

medl is specified in medl. The requirements in `spec/` are the contract; read `workflow/workflow.medl` and `workflow.edn` before making changes.

## Layout

- `spec/` — specification documents (`:spec` area)
- `test/corpus/` — implementation-independent conformance corpus (`:test` area)
- `test/inspections.medl` — human inspections for requirements no test can check (`:inspection` area)
- `src/medl/`, `test/medl/`, `editors/`, `tree-sitter-medl/` — implementation and implementation tests (`:impl` area)
- `.agents/skills/` — workflow skills (`unfold`, `fix`, `spec` belong to `:impl`; `triage`, `audit`, `exhaust` are tooling)
- `tools/` — project tooling (mutation testing, etc.)

## Commands

```sh
bb test           # full test suite
bb test-cljs      # conformance corpus through the ClojureScript build (clojure + node)
bb impl-test      # implementation tests for touched parts of :impl
bb open           # requirements waiting for an unfold
bb trace          # traceability and specification lint
bb check-change   # change-level gate (commit or PR range --base/--head)
bb check-complete # workspace completeness gate (trace + open)
bb stamp          # update working-tree EDN stamps (test/state/**/*.edn)
bb mutate         # mutation testing against the conformance corpus
bb medl <args>    # medl CLI (parse, analyze, rename, remove, lsp)
```

## Workflow rules

- Every commit or PR declares one change kind (`spec`, `inspect`, `unfold`, `spec+unfold`, `fix`, `test`, `refactor`, `tool`, `chore`), checked by `.githooks/commit-msg` and `bb check-change` against `workflow.edn`.
- Do not commit or stage `spec` or `inspect` changes without the person's approval (repository governance policy).
- Include a `Co-Authored-By:` trailer on agent commits.
- Never bypass hooks with `--no-verify`.
- Use the matching skill in `.agents/skills/` for workflow tasks: `spec`, `unfold`, `fix`, `triage`, `audit`, `exhaust`.
