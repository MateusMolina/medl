---
name: fix
description: Fix a bug in a medl implementation against the requirement it breaks - find the requirement, reproduce the bug as a failing conformance case, and fix the code; hand over to /spec when no requirement covers the behaviour. Use when the user says /fix, reports a bug, points at an issue, or describes medl behaving wrongly.
argument-hint: "<issue number | description of the wrong behaviour>"
---

# /fix: red first, against a requirement

Read first: `workflow/workflow.medl` (Changes) and `test/medl/corpus_test.clj` for the case shapes. Work on a branch.

1. **Reproduce.** Get the smallest input that shows the bug, the output expected and the output observed (`gh issue view <n>` for an issue).

2. **Find the requirement** it breaks (`bb index`, or grep `[:req` in `spec/`).
   - One clearly demands the expected output: continue.
   - None covers it, or one allows both outputs: this is not a fix. Hand over to `/spec` with the input as the witness.

3. **Red first.** Add a case with `:satisfy [:doc/id]`, and see it fail for the reported reason. If it passes, the bug is not what the report says: go back to the person. Prefer a new case to changing an existing one, which opens the requirements it satisfies again.

4. **Fix the cause,** not the symptom. Prefer the general correction over a special case, and remove code it makes unnecessary. `bb test` and `bb impl-test` must pass. When no case can reach the cause, also add an implementation test there.

5. **Commit** the case and the fix together, and offer to open the pull request. Leave `spec/`, `escalations/`, `test/state/` and `test/inspections.medl` alone.

Report the requirement restored, the case that guards it, the cause, any requirement left open because a case changed (for `/unfold`), and anything handed to `/spec`.
