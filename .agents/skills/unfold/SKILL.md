---
name: unfold
description: Unfold a medl specification - turn open requirements (all of them, or a chosen subset) into conformance tests, implementation and current EDN stamps in the state area, record escalations as :escalation blocks in the workspace, and commit as an unfold. Use when the user says /unfold, after a spec commit, or asks to implement the specification or the open requirements.
argument-hint: "[@doc/id ...]"
---

# /unfold: from approved requirements to tests, code and stamps

Every requirement already in the specification is part of the agreed contract. Your job is to bring the conformance corpus, the implementation, and the working-tree EDN stamps (`test/state/**/*.edn`) into line with it, and to hand back, as `:escalation` blocks with evidence, what the specification does not settle. Independent subsets of open requirements can be unfolded in parallel without touching each other's stamps.

Read before starting: `workflow/workflow.medl` (sections Traceability, Change kinds, Unfold, Escalation), `workflow.edn`, and the corpus runner (`test/medl/corpus_test.clj`) for the case shapes the corpus supports.

## 0. Preconditions

- `git status`: the `spec` area has no uncommitted changes. An uncommitted spec is not approved: stop and hand it to `/spec`, which commits it once the person approves.
- `git config core.hooksPath` is `.githooks`, so the commit will be checked.
- `bb test` passes before you start. If it does not, report it; do not fold unrelated repairs into the unfold.

## 1. The work list

`bb open --edn` gives the open requirements from the working tree (`spec/`, `test/state/`, `escalations/`). Each is `:removed` (an EDN stamp key is the endpoint of no requirement in `spec/`), `:escalated` (an unsettled `:escalation` links to it — waiting on a person), `:changed`, `:ref` (opened by the changed block in `:via` / `:via-endpoint`), `:added`, or `:settled` (a settled `:escalation` with `[:settled …]` awaits its witness test and removal).

If the user named specific `@doc/id` requirements (or a document/subset), scope this unfold to those; otherwise handle all open requirements except `:escalated` ones. Nothing actionable open means nothing to unfold: say so and stop.

## 2. For each requirement you handle

Handle `:removed` first, so you work in a smaller codebase.

- **Removed:** remove every EDN stamp whose key was that requirement's endpoint via `bb stamp @doc/old` (or the endpoint vector `'["spec/a/old.medl" :r]'`), and for each `@test`'s `:satisfy` entry pointing to that removed requirement, point it at the requirements that now ask what the case checks, or drop it when none does (`@workflow/unfold-repoint`). Delete every test case left with no `:satisfy` entry, then delete implementation that only those cases needed. Leave stale `@inspection`s for an `inspect` change (never touch the `inspection` area).

- **Added, changed, opened by a reference, or settled:**
  1. Read the requirement and every block it references. For `:settled` (or any requirement linked to a settled `:escalation` in `escalations/`), read the `:escalation` file directly: it holds the witness and the person's `[:settled …]` decision.
  2. Start from the `Cases:` list in the spec commit that opened it (`git log -n 5 --format=%B -- <spec files>`), if it has one: those are the cases the person saw. Write each one, in whatever shape fits; a case you change or leave out, say why in the commit. A listed case that contradicts the requirement's text follows the text: name it in the commit.
     Choose how a conformance case checks it: an existing case shape, or a new shape added to the corpus runner when the interface takes data in and gives data out. Conformance cases are data, independent of the implementation. Do not substitute an implementation test (Clojure under `test/medl/`) for a conformance case: implementation tests never count towards coverage.
  3. **Hunt the edge cases** the requirement's own wording points at, beyond the one case that shows it holds:
     - each condition both ways: "a block with an `:id`" → one with and one without;
     - each quantifier with none, one and several: "each of its targets" → zero targets, one, many;
     - each "only", "no other" or "other than" with an input that tempts a wrong answer: a reference in running text where only attributes count;
     - each input that two requirements both apply to, and what the two give together;
     - the witnesses of earlier escalations and the failures the generative tests found, for the requirements they concern.

     An edge case whose expected output the text does not settle is a witness, not a guess: escalate it (`@workflow/esc-underspecified`).
  4. Write the cases, each with `:satisfy [:doc/id]` (or a `satisfy.edn` in a directory case). Run them and confirm they fail for the reason the requirement gives.
  5. Implement until `bb test` passes. Prefer the general rule over a special case, and delete code that the change makes unnecessary.
     Run the implementation tests of every part of the `impl` area you touched: `bb impl-test` runs the commands `:impl-tests` in `workflow.edn` declares for the files you changed (`@workflow/impl-test-run`). Code that no conformance case can reach (protocol plumbing, file and git I/O, an invariant over every input) gets an implementation test there (`@workflow/impl-test-reach`), in that part's own language and framework, in the same unfold. A part with no test command (`nil`; `bb impl-test` names it) gets a line in the commit body saying what went untested. Implementation tests never count towards coverage; they guard what the corpus cannot.
  6. For a changed requirement, check every case that already satisfies it (`bb index` shows the `:satisfy` relations) against the new text, and update or delete what no longer matches (`@workflow/unfold-test-wrong`), naming each such test and the requirement in the commit description (`@workflow/unfold-test-wrong-named`).
  7. For a settled `:escalation` with a witness (or an unsettled `:escalation` resolved directly in a `spec+unfold` change), leave a conformance test built on that witness expecting the settled/resolved result (`@workflow/esc-witness-test`), then delete the `:escalation` file (`@workflow/esc-remove`).
  8. Stamp each requirement you unfolded with `bb stamp @doc/id ...` (or endpoint vectors `'["spec/path.medl" :id]'`; use `bb stamp --all` only when unfolding every open requirement). Every added or updated stamp MUST be `@current` (`@workflow/unfold-stamp`), and every file in the `state` area MUST read as a single top-level EDN map keyed by endpoint vectors (`@workflow/state-format`).

A case that contradicts the text of a requirement it satisfies is wrong, whichever requirement is open: correct or delete it (`@workflow/unfold-test-wrong`), and name the case and the requirement in the commit (`@workflow/unfold-test-wrong-named`). Never keep a case to defend a reading its requirement does not state.

## 3. When to stop and escalate

Escalate only with evidence. Without it, the problem is the implementation's and you keep working.

- **Underspecified** (`@workflow/esc-underspecified`): you can describe two implementations that both satisfy the requirement and an input on which they differ. That input and the two readings are the witness. Escalate it, and you may carry on under one reading, naming it: the escalation stays unsettled, so its cases are a proposal the person confirms or overturns with a `spec` change. Choose the reading that keeps the most of the specification's principles and the least special-casing.
- **Inconsistent** (`@workflow/esc-inconsistent`): a case satisfying another requirement fails. Treat it as an implementation defect (`@workflow/esc-defect`), unless the case contradicts that requirement (then it is a wrong case, above), or you can produce an input on which it and a requirement you handle demand different results. With that witness, stop work on both and escalate them.
- **Not checkable by a test:** no conformance case can check the requirement (it constrains people or agents rather than an interface). This is not an escalation: do what implementing it takes (code, skill text, documentation), stamp it (`bb stamp @doc/id`) so it leaves the unfold queue, and list it under `to inspect:` in the commit with one line on what the person should check. Only a person can write the `:inspection` that covers it (`@workflow/inspection`); do not write it for them, and do not write a test that only pretends to check it.
- **Budget** (`@workflow/esc-budget`): use `:unfold-budget` from `workflow.edn` if present, else 5 implement-and-test rounds per requirement. When it runs out, escalate, and say in the `:escalation` what you tried and which cases still fail (`@workflow/esc-budget-report`).

Record each escalation as a new unsettled `:escalation` file in the `escalation` area (e.g., `escalations/esc-<short-name>.medl`, one file per escalation, `@workflow/esc-record`), holding its witness when it has one (`@workflow/esc-record-witness`) and naming the reading you followed if you carried on (`@workflow/esc-record-reading`):

```medl
[:escalation [#esc-<short-name>]
  [:escalates @doc/r1 @doc/r2]
  "Witness: <input>. Reading 1 (followed): <result>. Reading 2: <result>."]
```

Never leave an escalated requirement with a `@current` stamp (`@workflow/esc-no-stamp`): do not stamp it, and remove any existing current stamp for it. Never modify any existing `:escalation`, add a settled `:escalation`, or remove an unsettled `:escalation` (`@workflow/esc-transition`).

An issue is optional. When the session ends with escalations the person has not settled, offer to draft them as issues (title `escalation: @doc/id <one line>`, the same body); file them with `gh issue create` once they agree.

## 4. Finish

- `bb test` passes, and so does `bb impl-test` (the tests of every part you touched).
- `bb trace`: no violation for the requirements you unfolded (no malformed `state` files under `@workflow/state-format`, no orphan escalations, no `@esc-no-stamp` violations). Report any remaining violations (uncovered inspection-only requirements, other open work) without fixing unrelated ones in this unfold.
- `bb open`: none of the requirements you unfolded remain open (only escalated requirements and any out-of-scope subset remain).

## 5. Commit

Commit tests, implementation, `state` stamps, `escalation` changes and free files (runner, tooling) together; never files in the `spec` or `inspection` area (`@workflow/kind-unfold`). Include a `Co-Authored-By:` trailer for attribution on agent commits.

```
unfold(<scope>): <what>

<body: what changed; each escalation file added and the reading followed;
each wrong case corrected, with the requirement it contradicted;
any untested impl parts>

unfolded: @doc/a @doc/b
to inspect: @doc/e (check that …)
escalated: escalations/esc-c.medl (@doc/c)
```

Never bypass the hook with `--no-verify`. If the hook rejects the commit, fix the cause.

## Report to the person

What was unfolded, what awaits the person's inspection and what to check, what was escalated and where (with witnesses and provisional readings), what `bb open` and `bb trace` still report, and any code you removed.
