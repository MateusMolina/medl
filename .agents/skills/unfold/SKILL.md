---
name: unfold
description: Unfold a medl specification - turn open requirements (all of them, or a chosen subset) into conformance tests, implementation and current EDN stamps in the state area, record escalations as :escalation blocks in the workspace, and commit as an unfold. Use when the user says /unfold, after a spec commit, or asks to implement the specification or the open requirements.
argument-hint: "[@doc/id ...]"
---

# /unfold: from approved requirements to tests, code and stamps

Every requirement already in the specification is part of the agreed contract. Your job is to bring the conformance corpus, the implementation, and the working-tree EDN stamps (`test/state/**/*.edn`) into line with it, and to hand back, as `:escalation` blocks with evidence, what the specification does not settle. Independent subsets of open requirements can be unfolded in parallel without touching each other's stamps.

Read before starting: `workflow/workflow.medl` (sections Traceability, What a change touches, Unfold, Escalation), `workflow.edn`, and the corpus runner (`test/medl/corpus_test.clj`) for the case shapes the corpus supports.

## 0. Preconditions

- `git status`: the `spec` area has no uncommitted changes. An uncommitted spec is not approved: stop and hand it to `/spec`.
- `git config core.hooksPath` is `.githooks`, so the `pre-commit` hook (`bb check-staged`) runs content checks on each draft commit.
- Every test that satisfies no open requirement passes before you start (`@workflow/tests-pass`). Tests landed by a spec change for open requirements may fail until this unfold implements them; if a test of a closed requirement fails, report it and do not fold unrelated repairs into the unfold.

## 1. The work list

`bb open --edn` gives the open requirements from the working tree (`spec/`, `test/state/`, `escalations/`). Each is `:removed` (an EDN stamp key is the endpoint of no requirement in `spec/`), `:escalated` (an unsettled `:escalation` links to it — waiting on a person), `:changed`, `:ref` (opened by the changed block in `:via` / `:via-endpoint`), `:test` (opened by a recorded test in `:via` / `:via-endpoint` whose digest changed or that was removed), `:added`, or `:settled` (a settled `:escalation` with `[:settled …]` awaits its witness test and removal).

If the user named specific `@doc/id` requirements (or a document/subset), scope this unfold to those; otherwise handle all open requirements except `:escalated` ones. Nothing actionable open means nothing to unfold: say so and stop.

## 2. For each requirement you handle

Handle `:removed` first, so you work in a smaller codebase.

- **Removed:** remove every EDN stamp whose key was that requirement's endpoint via `bb stamp @doc/old` (or the endpoint vector `'["spec/a/old.medl" :r]'`), and for each `@test`'s `:satisfy` entry pointing to that removed requirement, point it at the requirements that now ask what the case checks, or drop it when none does (`@workflow/unfold-repoint`). Delete every test case left with no `:satisfy` entry, then delete implementation that only those cases needed. Leave stale `@inspection`s for an `inspect` change (never touch the `inspection` area).

- **Added, changed, opened by a reference or test, or settled:**
  1. Read the requirement and every block it references. For `:settled` (or any requirement linked to a settled `:escalation` in `escalations/`), read the `:escalation` file directly: it holds the witness and the person's `[:settled …]` decision.
  2. Start from the conformance tests the `spec` commit landed in `test/corpus/` (and any `Cases:` list in `git log -n 5 --format=%B -- <spec files>`): those are the cases the person approved alongside the specification (`@workflow/uc-contract`). Keep them as written unless one contradicts the requirement's text (`@workflow/unfold-test-wrong`, which must then follow `@workflow/test-change-named` below); add further cases for any aspect or edge case not yet covered.
     Choose how a conformance case checks it: an existing case shape, or a new shape added to the corpus runner when the interface takes data in and gives data out. Conformance cases are data, independent of the implementation. Do not substitute an implementation test (Clojure under `test/medl/`) for a conformance case: implementation tests never count towards coverage.
  3. **Hunt the edge cases** the requirement's own wording points at, beyond the one case that shows it holds:
     - each condition both ways: "a block with an `:id`" → one with and one without;
     - each quantifier with none, one and several: "each of its targets" → zero targets, one, many;
     - each "only", "no other" or "other than" with an input that tempts a wrong answer: a reference in running text where only attributes count;
     - each input that two requirements both apply to, and what the two give together;
     - the witnesses of earlier escalations and the failures the generative tests found, for the requirements they concern.

     An edge case whose expected output the text does not settle is a witness, not a guess: escalate it (`@workflow/esc-underspecified`).
  4. Write the cases, each with `:satisfy [:doc/id]` (or a `satisfy.edn` in a directory case). Run them and confirm they fail for the reason the requirement gives.
  5. Implement until every test that satisfies no remaining open requirement passes (`@workflow/tests-pass`; `bb test` runs all tests and must pass once every open requirement is unfolded). Prefer the general rule over a special case, and delete code that the change makes unnecessary.
     Run the implementation tests of every part of the `impl` area you touched: `bb impl-test` runs the commands `:impl-tests` in `workflow.edn` declares for the files you changed (`@workflow/impl-test-run`). Code that no conformance case can reach (protocol plumbing, file and git I/O, an invariant over every input) gets an implementation test there (`@workflow/impl-test-reach`), in that part's own language and framework, in the same unfold. A part with no test command (`nil`; `bb impl-test` names it) gets a line in the commit body saying what went untested. Implementation tests never count towards coverage; they guard what the corpus cannot.
  6. For a changed requirement, check every case that already satisfies it (`bb corpus-index` / `bb index` shows the `:satisfy` relations) against the new text, and update or delete what no longer matches (`@workflow/unfold-test-wrong`). Whenever this unfold changes the digest of or removes any test that satisfies a requirement remaining in `spec/`, the change description (pull request title/body or commit message) MUST name the test (its id as `bb corpus-index` prints it), name a requirement `@doc/id` it satisfies, and show the output the test expected and the output the requirement requires for the test's input (`@workflow/test-change-named`).
  7. For a settled `:escalation` with a witness (or an unsettled `:escalation` resolved directly alongside a spec edit), leave a conformance test built on that witness expecting the settled/resolved result (`@workflow/esc-witness-test`), then delete the `:escalation` file (`@workflow/esc-remove`). Note that removing or adding a file in `escalations/` touches the `escalation` area and requires an owner's approval to land (`@workflow/approval`).
  8. Stamp each requirement you unfolded with `bb stamp @doc/id ...` (or endpoint vectors `'["spec/path.medl" :id]'`; use `bb stamp --all` only when unfolding every open requirement). `bb stamp` records `:tests {<test endpoint> <test digest> …}` for every test that satisfies the requirement (`@workflow/unfold-stamp-tests`); run it after all test edits for that requirement are in place. Every added or updated stamp MUST be `@current` (`@workflow/unfold-stamp`), pair every satisfying test under `:tests` (`@workflow/unfold-stamp-tests`), and every file in the `state` area MUST read as a single top-level EDN map keyed by endpoint vectors (`@workflow/state-format`).

A case that contradicts the text of a requirement it satisfies is wrong, whichever requirement is open: correct or delete it (`@workflow/unfold-test-wrong`), and in the commit description name the test id (as `bb corpus-index` prints it), a requirement `@doc/id` it satisfies, the output it expected and the output the requirement requires (`@workflow/test-change-named`). Never keep a case to defend a reading its requirement does not state.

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

Never leave an escalated requirement with a `@current` stamp (`@workflow/esc-no-stamp`): do not stamp it, and remove any existing current stamp for it. Only add new unsettled `:escalation` files or remove settled ones you handled; never modify an existing `:escalation` or remove an unsettled one (settling or dropping an unsettled escalation is the owner's call). Because adding or removing a file in `escalations/` touches the `escalation` area, the change needs an `@workflow/owner`'s approval (`.github/CODEOWNERS`, `@workflow/approval`) to land — always say so in your report when you escalate.

An issue is optional. When the session ends with escalations the person has not settled, offer to draft them as issues (title `escalation: @doc/id <one line>`, the same body); file them with `gh issue create` once they agree.

## 4. Finish

- Every test that satisfies no remaining open requirement passes (`@workflow/tests-pass`; `bb test` runs all tests), and `bb impl-test` passes for every part of `impl` you touched.
- `bb trace`: no violation for the requirements you unfolded (no malformed `state` files under `@workflow/state-format`, no orphan escalations, no `@esc-no-stamp` violations). Report any remaining violations (uncovered inspection-only requirements, other open work) without fixing unrelated ones in this unfold.
- `bb open`: none of the requirements you unfolded remain open (only escalated requirements and any out-of-scope subset remain).

## 5. Commit

Commit tests, implementation, `state` stamps, `escalation` changes and free files (runner, tooling) together; never files in the `spec` or `inspection` area. Messages are free (use `unfold(<scope>): <what>` as a convention; no check reads the prefix, though `bb check-change` checks `@workflow/test-change-named` on the PR/change description). Include a `Co-Authored-By:` trailer for attribution on agent commits.

```
unfold(<scope>): <what>

<body: what changed; each escalation file added and the reading followed;
each changed or removed test of a remaining requirement (@workflow/test-change-named):
  <test-id> (@doc/id): expected <old>, required <new>;
any untested impl parts>

unfolded: @doc/a @doc/b
to inspect: @doc/e (check that …)
escalated: escalations/esc-c.medl (@doc/c)
```

Never bypass the hook with `--no-verify`. If `pre-commit` (`bb check-staged`) or `bb check-change` rejects the change, fix the cause.

## Report to the person

What was unfolded, what awaits the person's inspection and what to check, what was escalated and where (with witnesses, provisional readings, and noting that touching `escalations/` requires an owner's approval to land under `@workflow/approval`), what `bb open` and `bb trace` still report, and any code you removed.
