---
name: exhaust
description: Run every change an agent can make in a medl project without a person, until none is left - unfold the open requirements, fix what breaks a requirement, add the cases bb mutate finds missing, and refactor away code that changes nothing - each as its own commit, round after round; then report what only a person can take on (spec changes, inspections, escalations, decisions). Use when the user says /exhaust, or asks to run all possible unfolds, fixes, tests and refactors.
argument-hint: "[--since <rev>]"
---

# /exhaust: every change that needs no person

The workflow (`workflow/workflow.medl`, What a change touches) splits work by the areas it touches: changes to `spec`, `inspection` or `escalation` require an owner's approval (`@workflow/approval`), while changes to `test`, `state` and `impl` (unfolds without escalations, fixes, test additions, refactors) are checked by tools and need no person. Exhaust runs the second group until a round makes no commit, then hands the person everything that waits on them. It is `/unfold`, `/fix` and the action half of `/audit`, in a loop.

Read before starting: `workflow/workflow.medl` (Principles, Traceability, What a change touches, Unfold, Escalation), `workflow.edn`, and the skills it drives: `.agents/skills/unfold/SKILL.md`, `.agents/skills/fix/SKILL.md`, `.agents/skills/audit/SKILL.md`. Each change follows its own skill exactly; this one only decides the order and when to stop.

## 0. Preconditions

- `git status`: the `spec` and `inspection` areas have no uncommitted changes. An uncommitted spec is not approved: stop and hand it to `/spec`. Leave other uncommitted files alone, and never stage them.
- `git config core.hooksPath` is `.githooks`.
- Every test that satisfies no open requirement passes (`@workflow/tests-pass`). If a test of a closed requirement fails, that failure is the first item: a `/fix` when a requirement demands what fails, else stop and report it. (Tests of open requirements landed by a spec change are expected to fail until step 1 unfolds them.)
- Note the base: the `--since` argument, or `HEAD`. The mutation rounds compare against it.

## 1. A round

Do these in order, each to the end before the next; every step that changes something ends in a commit of its own (messages are free; use the workflow vocabulary like `unfold(…): …`, `fix(…): …`, `test(…): …`, `refactor(…): …` as a convention).

1. **Unfold.** `bb open --edn`. If anything other than `:escalated` requirements is open (including `:settled` escalations), run `/unfold` on it. Unsettled `:escalated` requirements alone wait for an owner-approved spec change. If an unfold adds or removes an escalation, note in the final report that the change touches `escalations/` and needs an owner's approval to land (`@workflow/approval`).
2. **Fix.** Collect the violations the work so far has shown, each with the requirement it breaks:
   - the known defects the last unfolds and fixes recorded as not fixed in their commits;
   - failures of the generative tests and of any check the project runs beside the corpus, such as every highlighter classing the documents of `spec/` alike (`@highlight/highlight-class`);
   - what you noticed while working: a parser reading that contradicts a requirement, a case that should exist.

   Run `/fix` on each, one commit each. One that no requirement clearly decides is not a fix: keep it as a witness for the report (`/fix` step 2).
3. **Test.** `bb mutate --since <base> --edn <scratch>/mutants.edn` (in the background when it is long). Sort each surviving or unreached mutant as `/audit` step 2 does. Write the cases for every corpus gap where the implementation is right, rerun `bb mutate` on the touched files to confirm the mutants they target are killed, and commit them as one test change, with an entry in `tools/equivalent-mutants.edn` for each mutant sorted as equivalent, and without the entries `bb mutate` reports stale. If a test change alters the digest of or removes an existing test rather than only adding new ones, name the test id (as `bb corpus-index` prints it), a requirement `@doc/id` it satisfies, and the expected vs required outputs (`@workflow/test-change-named`). A gap where the implementation is wrong goes back to step 2.
4. **Refactor.** For an equivalent mutant whose form can be simplified away, such as a flag no caller reads or a `first` of a one-element list, make the simpler form and commit it as a refactor (the `impl` area only, every test that satisfies no open requirement passing before and after, `@workflow/tests-pass`). Code no requirement asks for that changes a result is not a refactor here: removing it is the person's call, so keep it for the report.

After each commit, `bb test` and `bb trace` must pass as they did before it. Then start the next round. Stop when a round makes no commit.

## 2. Budget

- An item that resists 5 implement-and-test rounds stops (`@workflow/esc-budget`): in an unfold, escalate it; otherwise drop it from the round and report what you tried.
- A change that needs a design decision the person has not taken (a new dependency, an external tool, reversing what a README or a principle states) is not made: report it with the options, each shown on a concrete input with what it gives.

## 3. Report to the person

Short, in this order:

- the commits made, as a table: kind, short hash, and the requirement each unfolded, restored or covered;
- what waits on the person:
  - escalations, each with its witness and the reading followed;
  - witnesses and missing requirements, ready for `/spec`;
  - requirements `bb trace` reports uncovered that only an `inspect` change can cover;
  - code no requirement asks for, proposed for removal;
  - decisions the budget stopped at;
- known limits the commits recorded, and whether the commits are pushed.

Offer to file the escalations and witnesses as issues; file them only on agreement.

## Do not

- commit a spec or inspection change, start `/spec`, or write an inspection: those alter the contract or human verdicts and stay with the person (`@workflow/approval`);
- bypass the hook with `--no-verify`, push, or close, comment on or file issues without the person's agreement;
- mix unrelated work into one commit: keep an unfold, a fix found along the way, a test addition and a refactor in separate commits for review;
- keep going past a round that changed nothing.
