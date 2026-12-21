---
name: spec
description: Shape a change to a medl specification together with the person - add, reword, generalize or remove requirements, keeping one consistent abstraction - draft it, and commit it once they approve. Use when the user says /spec, wants to add, change or remove a requirement or definition, or when an unfold or fix handed back a specification problem (an escalation, a witness, a missing requirement).
argument-hint: "<topic | issue number | escalation>"
---

# /spec: the person decides, you draft and challenge

A change touching the `spec` area alters the contract, so an `@workflow/owner` (the person, enforced via `.github/CODEOWNERS` on pull requests, `@workflow/approval`) leads and approves both the specification text and the conformance tests that show it (`@workflow/uc-contract`). You help them state it well, and land it only once they approve both (on the pull request, or before committing directly to `main`). A spec change and its unfold may land as one pull request or as two.

Read before starting:
- `workflow/workflow.medl`: the workflow, its principles, concepts and requirements. Follow it.
- `workflow.edn`: which files are the `spec`, `test` and `escalation` areas.
- The specification documents the change touches, and `test/medl/corpus_test.clj` for the corpus case shapes.

## Steps

1. **State the change back** in one or two sentences and confirm it with the person. If it comes from an issue or an escalation, read it first and restate its witness: the input on which the specification is silent or contradicts itself. Active escalations live as `:escalation` blocks in the `escalation` area (e.g. `escalations/*.medl`), listed as `escalated` by `bb open` (`gh issue view <n>` when an issue was also filed).

2. **Remove before adding.** Search for requirements and definitions that already cover the ground (`bb index`, or grep for `[:req` and `[:def` in the spec area). Propose, in this order: deleting something that the change makes unnecessary, generalizing an existing requirement, and only then adding one. Show the candidates you found.

3. **Find the abstraction.** Ask what general rule covers the case. A requirement states that rule, not the case that motivated it. If the person describes one use case, offer the rule and check that the use case follows from it.

4. **One testable statement per requirement.** For each requirement you draft, name the conformance case that would check it: its input, and the output expected. If you cannot, the text is rationale, or several requirements, or still ambiguous. If two reasonable readings exist, show both with an input where they differ, and let the person choose.

5. **Reuse concepts.** Write every defined concept as a reference (`@id`, `@doc/id`) to its definition. Add a `:def` only when none fits, in the document where the concept belongs.

   **Definitions define, requirements require** (`workflow/workflow.medl`, Principles). A `:def` says what a term means; each rule about what an implementation does with the term is a `:req` of its own that references it. A sentence in a `:def` that an implementation could get wrong (an output, an order, a place, what hides or ends something) is a rule: draft it as a requirement, and name its conformance case as step 4 asks. When the rules split from one definition can apply to the same input, order them so they cannot demand two results: the ones that exclude come first, and the ones that choose say they choose among what the others leave.

   Keep RFC 2119 keywords (`MUST`, `SHOULD`, `MAY`) in requirements only; rationale explains in plain words.

   **State what holds now** (`workflow/workflow.medl`, Writing requirements). A sentence that only makes sense against an earlier version or a rejected alternative ("X is a feature of Y, not a requirement of Z", "no longer", "instead of the old …") is the change's rationale, not the specification's: put it in the body of the commit message you hand over, not in the text.

6. **Draft in the working tree,** in the `spec`, `test` and `escalation` areas only: no inspections, no stamps, no implementation (unless you and the person chose to unfold in the same pull request). For each requirement the change opens, draft the conformance cases in the `test` area that show it, each with `:satisfy [:doc/id]` (or `satisfy.edn` in a directory case), so the person approves the specification and those tests together (`@workflow/uc-contract`). Tests of open requirements may fail until `/unfold` implements them (`@workflow/tests-pass`). A requirement that no conformance case can check is covered by a person's `:inspection` after the unfold; say so to the person.

   **Settle or remove escalations.** When resolving an `:escalation` that has a witness for a requirement that remains in the specification, add a `[:settled "…"]` child stating the settled reading (`@workflow/esc-resolve`); the next `/unfold` turns its witness into a test and removes the file. When dropping the requirement or resolving an escalation with no witness, remove the escalation file. Never touch `test/inspections.medl` — inspections record requirement fingerprints and automatically become stale when edited. Give each requirement a short kebab-case `:id`, grouped by theme like its neighbours. Follow the house style of the file (sentence per line where the file does so).

7. **Check the draft:**
   - `bb medl parse <file>` shows no `:error` node.
   - every reference resolves (the language server's diagnostics, or check each `@id` names a block that carries `#id`).
   - `bb corpus-index` runs cleanly and lists each drafted test with its `:digest` and `:satisfy` targets (no orphan tests, and every `:satisfy` resolves to a requirement). Tests of open requirements may fail until `/unfold` runs (`@workflow/tests-pass`); tests of untouched requirements should still pass.
   - `bb open` lists exactly the requirements the person meant to open: nothing missing, nothing surprising. A changed block opens every requirement that references it, a definition, another requirement, a table or a document alike; say so when that happens.

8. **Independent review** (`@workflow/spec-review`). Before handing a drafted change touching the `spec` area to a person, have an agent that did not draft it review its edits to the `spec` and `test` areas: a fresh subagent with no inherited conversation context (never a fork, which would inherit your reasoning). Give it only what a reviewer needs, and ask for findings, not edits:

   > Review this draft of a medl specification change; do not edit any file. Read `workflow/workflow.medl` (Principles, Writing requirements, Review and tracking) and the Principles section of every document the diff touches, then the diff (`git diff -- spec/ test/corpus/ escalations/` plus any untracked files under those paths) and the text around it. For each place the draft breaks a principle or a writing rule (remove before adding, the abstraction over the use case, reuse concepts, definitions define and requirements require, one testable statement per requirement, RFC 2119 keywords only in requirements, the specification states what holds now), for each `:def` the diff touches that still holds a rule, for any two requirements of the draft that demand different results on one input, and for each requirement no conformance case could check, report: the location, the principle, what is wrong, a proposed fix, and whether the fix is clear or a decision for the person. Also check necessity (`@workflow/spec-review-necessity`: "The review @spec-review asks for MUST report each part of the text of a @requirement `r` that the @change adds or changes without which every @test that satisfies `r` would still follow from the @requirement[:pl] it satisfies.") and sufficiency (`@workflow/spec-review-sufficiency`: "The review @spec-review asks for MUST report each @test the @change adds or changes whose expected output does not follow from the @requirement[:pl] it satisfies."). For a decision, give its witness: a concrete medl input, and for each option the output, report or edit it gives. Report nothing else.

   Wait for its report. Apply every clear fix you agree with, and run the checks of step 7 again. Keep each decision, and each finding you disagree with and why, for the hand-over: every finding is either resolved or brought to the person (`@workflow/spec-review-findings`).

   **Make every decision concrete before handing it over.** A decision stated only in words ("endpoints are no longer unique", "dotted ids are unreachable") is too imprecise to decide on. For each one, write a small, complete medl input that shows the problem, and for each option what that input gives: the compiled tree, the `[:resolved …]` mark or `[:report …]`, the edit, the highlight, whatever the option changes. Add what the option does to documents that exist today (an example from `spec/` or a user's repository is best). Check each claimed output against the text of the draft, and against `bb medl parse` where the parser already behaves that way. List the recommended option first, marked as recommended, and say why; then the others. Show the draft as it stands, when useful, as a reference row after the options, never as the first one.

9. **Hand over.** Summarize what changed and the open list, with what the review found: the fixes applied, and the decisions the person must take, each with its witness input and what each option gives on it (step 8), then show the commit / pull request description you will use once they approve (messages are free — `spec(<scope>): <what>` is a convention, not checked by any tool), with the attribution trailer the repository asks for on agent commits:

   ```
   git add <spec files> <test files> <escalation files, if any were settled or removed>
   git commit -F - <<'EOF'
   spec(<scope>): <what>

   <why it changed: what was dropped or replaced, and why>

   Cases:
   - @doc/id: <test id> — <input> -> <expected output>

   <attribution trailer>
   EOF
   ```

   The `Cases:` list points at the drafted corpus cases that the person approves alongside the specification: one line each, naming the test id, input and expected output, for every requirement the change opens, and above all for every case whose expected output the person decided.

   On a pull request, the owner approves both the specification and its tests there (`.github/CODEOWNERS`, `@workflow/approval`); when working directly on `main`, commit only once the person approves both, as "approve, commit it", and say that `/unfold` is the next step. When they commit or approve it themselves instead, that is the approval.

## Do not

- land a change touching `spec` or `escalation` before the owner approves both the specification and its tests (on the pull request or before committing to `main`)
- touch implementation, stamps or inspections to "make the spec work"
- add requirements or checks that enforce the principles themselves: the principles are rationale
- leave a requirement that you could not describe a conformance case for without saying so
