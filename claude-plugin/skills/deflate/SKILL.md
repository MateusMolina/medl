---
name: deflate
description: Deflate a medl specification - turn every open requirement (added, changed, removed, or opened by a changed definition since the last deflate) into conformance tests and implementation, escalate the ones the specification does not settle, and commit as a deflate. Use when the user says /deflate, after a spec commit, or asks to implement the specification or the open requirements.
argument-hint: [--since <rev>] [requirement ids to start with]
---

# /medl:deflate: from approved requirements to tests and code

Every requirement in the committed specification is approved (`@workflow/spec-human`). Your job is to bring the conformance corpus and the implementation into line with it, and to hand back, with evidence, what the specification does not settle. This runs mostly without the person; they see the result and the escalations.

Read before starting: `spec/workflow.medl` (sections Traceability, Change kinds, Deflate, Escalation), `workflow.edn`, and the golden runner (`test/medl/golden_test.clj`) for the case shapes the corpus supports.

## 0. Preconditions

- `git status`: the `spec` area has no uncommitted changes. An uncommitted spec is not approved: stop and ask the person to commit it (via `/medl:spec`).
- `git config core.hooksPath` is `.githooks`, so the commit will be checked.
- `bb test` passes before you start. If it does not, report it; do not fold unrelated repairs into the deflate.

## 1. The work list

`bb medl open --edn` gives the open requirements since the last deflate (`--since <rev>` to override). Each is `:added`, `:changed`, `:removed`, or `:def` (opened by the changed definition in `:via`). Nothing open means nothing to deflate: say so and stop.

## 2. For each open requirement

Handle `:removed` first, so you work in a smaller codebase.

- **Removed:** delete every conformance case whose `:satisfy` entries all point to removed requirements (`@workflow/deflate-remove`), then delete implementation that only those cases needed.

- **Added, changed, or opened by a definition:**
  1. Read the requirement and every definition it references. For `:def`, read the old and new definition (`git show <last-deflate>:<file>`) and decide whether the requirement's meaning changed.
  2. Choose how a conformance case checks it: an existing case shape, or a new shape added to the golden runner when the interface takes data in and gives data out. Conformance cases are data, independent of the implementation. Do not substitute an implementation test (Clojure under `test/medl/`) for a conformance case: implementation tests never count towards coverage.
  3. Write the cases, each with `:satisfy [:doc/id]` (or a `satisfy.edn` in a directory case). Run them and confirm they fail for the reason the requirement gives.
  4. Implement until `bb test` passes. Prefer the general rule over a special case, and delete code that the change makes unnecessary.
  5. For a changed requirement, check every case that already satisfies it (`bb medl index` shows the `:satisfy` relations) against the new text, and update or delete what no longer matches (`@workflow/deflate-complete`).

## 3. When to stop and escalate

Escalate only with evidence. Without it, the problem is the implementation's and you keep working.

- **Underspecified** (`@workflow/esc-underspecified`): you can describe two implementations that both satisfy the requirement and an input on which they differ. That input and the two readings are the witness. Stop work on that requirement and continue with the others.
- **Inconsistent** (`@workflow/esc-inconsistent`): a case satisfying another requirement fails. Treat it as an implementation defect, unless you can produce an input on which the two requirements demand different results. With that witness, escalate both.
- **Not checkable by a test:** no conformance case can check the requirement (it constrains people or agents rather than an interface). This is not an escalation: do what implementing it takes (code, skill text, documentation), then list it under `to inspect:` in the commit with one line on what the person should check. Only a person can write the `:inspection` that covers it (`@workflow/inspection`); do not write it for them, and do not write a test that only pretends to check it.
- **Budget** (`@workflow/esc-budget`): use `:deflate-budget` from `workflow.edn` if present, else 5 implement-and-test rounds per requirement. When it runs out, escalate with what you tried and which cases still fail.

Draft each escalation as an issue: title `escalation: @doc/id <one line>`, body with the requirements involved, the witness (input, readings, expected results), and what you tried (`@workflow/esc-record`). Show the drafts to the person and file them with `gh issue create` once they agree, or directly if they told you to file without asking. If `gh` is unavailable, give them the text.

## 4. Finish

- `bb test` passes.
- `bb medl trace`: no violation for the requirements you deflated. Report the remaining violations (other requirements, orphan cases) without fixing them in this deflate.
- Every open requirement is either deflated or escalated (`@workflow/deflate-names`).

## 5. Commit

Commit tests, implementation and free files (runner, tooling) together; never files in the `spec` or `inspection` area (`@workflow/kind-deflate`). Name every open requirement in the message; the hook rejects a deflate that misses one:

```
deflate(<scope>): <what>

deflated: @doc/a @doc/b
to inspect: @doc/e (check that …)
escalated: @doc/c (#12)
```

Never bypass the hook with `--no-verify`. If the hook rejects the commit, fix the cause.

## Report to the person

What was deflated, what awaits the person's inspection and what to check, what was escalated and why (with the witnesses), what `bb medl trace` still reports, and any code you removed.
