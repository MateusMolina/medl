---
name: spec
description: Shape a change to a medl specification together with the person - add, reword, generalize or remove requirements, keeping one consistent abstraction - and draft it for them to approve by committing. Never commits. Use when the user says /spec, wants to add, change or remove a requirement or definition, or when a deflate or fix handed back a specification problem (an escalation, a witness, a missing requirement).
argument-hint: <topic | issue number | escalation>
---

# /spec: the person decides, you draft and challenge

A `spec` change is the one change a person leads (`@workflow/spec-human`). You help them state it well; they approve it by committing it. You never commit a spec change, and a commit you made would be rejected by the hook anyway.

Read before starting:
- `spec/workflow.medl`: the workflow, its principles, concepts and requirements. Follow it.
- `workflow.edn`: which files are the `spec` area.
- The specification documents the change touches.

## Steps

1. **State the change back** in one or two sentences and confirm it with the person. If it comes from an issue or an escalation, read it first and restate its witness: the input on which the specification is silent or contradicts itself. Escalations are recorded in the last deflate's commit: `bb open` lists them as `escalated`, and `git log -1 --format=%B <rev>` of that deflate gives the witness and the reading it followed (`gh issue view <n>` when one was filed).

2. **Remove before adding.** Search for requirements and definitions that already cover the ground (`bb index`, or grep for `[:req` and `[:def` in the spec area). Propose, in this order: deleting something that the change makes unnecessary, generalizing an existing requirement, and only then adding one. Show the candidates you found.

3. **Find the abstraction.** Ask what general rule covers the case. A requirement states that rule, not the case that motivated it. If the person describes one use case, offer the rule and check that the use case follows from it.

4. **One testable statement per requirement.** For each requirement you draft, name the conformance case that would check it: its input, and the output expected. If you cannot, the text is rationale, or several requirements, or still ambiguous. If two reasonable readings exist, show both with an input where they differ, and let the person choose.

5. **Reuse concepts.** Write every defined concept as a reference (`@id`, `@doc/id`) to its definition. Add a `:def` only when none fits, in the document where the concept belongs. Keep RFC 2119 keywords (`MUST`, `SHOULD`, `MAY`) in requirements only; rationale explains in plain words.

   **State what holds now** (`spec/workflow.medl`, Writing requirements). A sentence that only makes sense against an earlier version or a rejected alternative ("X is a feature of Y, not a requirement of Z", "no longer", "instead of the old …") is the change's rationale, not the specification's: put it in the body of the commit message you hand over, not in the text.

6. **Draft in the working tree,** in the `spec` area, plus the withdrawals described below: no tests, no implementation (`@workflow/kind-spec`). A requirement that no conformance case can check is covered by a person's `:inspection` after the deflate; say so to the person.

   **Withdraw stale inspections.** If the draft opens a requirement that an `:inspection` satisfies (in the `inspection` area), remove that inspection in the same draft (`@workflow/inspection-withdraw`); the person inspects again after the next deflate. The hook rejects the spec commit otherwise. Give each requirement a short kebab-case `:id`, grouped by theme like its neighbours. Follow the house style of the file (sentence per line where the file does so).

7. **Check the draft:**
   - `bb medl parse <file>` shows no `:error` node.
   - every reference resolves (the language server's diagnostics, or check each `@id` has a `{#id}`).
   - `bb open` lists exactly the requirements the person meant to open: nothing missing, nothing surprising. A changed definition opens every requirement that references it; say so when that happens.

8. **Hand over.** Summarize what changed and the open list, then give the person the commit to make themselves, with no agent trailer:

   ```
   git add <spec files> <inspection files, if any were withdrawn>
   git commit -m "spec(<scope>): <what>" -m "<why it changed: what was dropped or replaced, and why>"
   ```

   Tell them the commit is the approval, and that `/deflate` is the next step.

## Do not

- commit, stage on the person's behalf, or add a `Co-Authored-By` line to a spec commit
- touch tests or implementation to "make the spec work"
- add requirements or checks that enforce the principles themselves: the principles are rationale
- leave a requirement that you could not describe a conformance case for without saying so
