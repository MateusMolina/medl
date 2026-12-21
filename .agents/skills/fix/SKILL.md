---
name: fix
description: Fix a bug in a medl implementation against the requirement it breaks - find the requirement, reproduce the bug as a failing conformance case, fix the code, and commit as a fix naming the requirement; hand over to /spec when no requirement covers the behaviour. Use when the user says /fix, reports a bug, points at an issue, or describes medl behaving wrongly.
argument-hint: "<issue number | description of the wrong behaviour>"
---

# /fix: red first, against a requirement

A fix corrects an implementation that violates a requirement (`@workflow/fix-names`, `@workflow/fix-test`). A defect that no requirement covers is not a fix: it is a missing requirement, and belongs to `/spec`.

Read before starting: `workflow/workflow.medl` (What a change touches), `workflow.edn`, and the corpus runner (`test/medl/corpus_test.clj`) for the case shapes.

## Steps

1. **Read the report.** For an issue, `gh issue view <n>`. Get the smallest input that shows the wrong behaviour, the output expected and the output observed. If the report has no input, build one and confirm it reproduces.

2. **Find the requirement** that the behaviour violates: search the `spec` area (`bb index`, grep `[:req`). Then decide:
   - A requirement clearly demands the expected output: continue.
   - No requirement covers the behaviour: stop. Summarize the gap (input, expected, why it matters) and hand over to `/spec`. Do not fix it as a bug.
   - A requirement covers it but allows both outputs: that is an underspecified requirement. Hand over to `/spec` with the input as the witness.

3. **Red first.** Add a conformance case, or strengthen an existing one, with `:satisfy [:doc/id]` for that requirement. Run `bb test` and confirm it fails, and fails for the reported reason. If it passes, the bug is not what the report says: go back to the person with what you found.

4. **Fix the cause,** not the symptom. Prefer the general correction over a special case for the reported input, and remove code the correction makes unnecessary. `bb test` must pass, including every case that passed before, and so must `bb impl-test`, which runs the tests `workflow.edn` declares for every part of the `impl` area you touched (`@workflow/impl-test-run`). When the cause lies in code no conformance case can reach, also add an implementation test there, in that part's own language and framework.

5. **Commit** the case and the fix together, naming the requirement (`@workflow/fix-names`). Messages are free (use `fix(<scope>): <what> @doc/id` as a convention; no check enforces the prefix). If the fix changes the digest of or removes an existing test that satisfies a requirement still in `spec/`, the change description (pull request title/body or commit message) MUST also name that test (its id as `bb corpus-index` prints it), name a requirement `@doc/id` it satisfies, and show the output the test expected and the output the requirement requires for its input (`@workflow/test-change-named`, checked by `bb check-change`):

   ```
   fix(<scope>): <what> @doc/id

   <if an existing test was changed or removed:
    <test-id> (@doc/id): expected <old>, required <new>>

   Fixes #<n>.
   ```

   Never touch the `spec`, `inspection`, `state` or `escalation` area in a fix, and never bypass the hook with `--no-verify`.

## Report to the person

The requirement restored, the case that now guards it, the cause, and anything you handed over to `/spec` instead.
