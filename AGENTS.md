# medl

medl is specified in medl. The requirements in `spec/` are the contract; read `spec/workflow.medl` and `workflow.edn` before making changes.

## Layout

- `spec/` — specification documents (`:spec` area)
- `test/corpus/` — implementation-independent conformance corpus (`:test` area)
- `test/inspections.medl` — human inspections for requirements no test can check (`:inspection` area)
- `src/medl/`, `test/medl/`, `editors/`, `tree-sitter-medl/` — implementation and implementation tests (`:impl` area)
- `.agents/skills/` — workflow skills (`unfold`, `fix`, `spec` belong to `:impl`; `triage`, `audit`, `exhaust` are tooling)
- `tools/` — project tooling (mutation testing, etc.)

## Commands

```sh
bb test          # full test suite
bb test-cljs     # conformance corpus through the ClojureScript build (clojure + node)
bb impl-test     # implementation tests for touched parts of :impl
bb open          # requirements waiting for an unfold
bb trace         # traceability and specification lint
bb mutate        # mutation testing against the conformance corpus
bb medl <args>   # medl CLI (parse, analyze, rename, remove, lsp)
```

## Workflow rules

- Every commit declares one change kind (`spec`, `inspect`, `unfold`, `fix`, `test`, `refactor`, `tool`, `chore`), checked by `.githooks/commit-msg` against `workflow.edn`.
- Never commit or stage `spec` or `inspect` changes — a person approves them by committing (`@workflow/spec-human`).
- Include a `Co-Authored-By:` trailer matching `:agent-pattern` in `workflow.edn` on agent commits (`@workflow/spec-human`).
- Never bypass hooks with `--no-verify`.
- Use the matching skill in `.agents/skills/` for workflow tasks: `spec`, `unfold`, `fix`, `triage`, `audit`, `exhaust`.
