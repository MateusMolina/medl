---
name: spec
description: Shape a change to a medl specification together with the person - add, reword, generalize or remove requirements, keeping one consistent abstraction - and draft it with the conformance cases that show it. Use when the user says /spec, wants to add, change or remove a requirement or definition, or when an unfold or fix handed back a specification problem (an escalation, a witness, a missing requirement).
argument-hint: "<topic | issue number | escalation>"
---

# /spec: the person decides, you draft and challenge

A spec change alters the contract, so the person decides the text and the cases that show it, and a maintainer approves both by merging the pull request (`@workflow/approval`).

Read first: `workflow/workflow.medl`, the specification documents the change touches, and `test/medl/corpus_test.clj` for the case shapes.

## 1. Shape it

1. **State the change back** in one or two sentences and confirm it. For an issue or an escalation, restate its witness: the input on which the specification is silent or contradicts itself.
2. **Remove before adding.** Find the requirements and definitions that already cover the ground (`bb index`, or grep `[:req` and `[:def`) and show them. Propose deleting first, then generalizing, and only then adding.
3. **Find the abstraction:** the weakest rule that still forces the behaviours wanted. If the person describes one use case, offer the rule and check that the case follows from it. Unless one rule is obvious, brainstorm the options with examples before drafting.

## 2. Draft it

Work on a branch, in `spec/`, `test/corpus/` and `escalations/` only, unless you agreed to unfold in the same pull request.

- **One testable statement per requirement.** Name the case that would check it: input and expected output. If you cannot, it is rationale, several requirements, or ambiguous. If two readings exist, show an input where they differ and let the person choose.
- **Reuse concepts** as references (`@id`, `@doc/id`). Add a `:def` only when none fits, in the document where it belongs.
- **Definitions define, requirements require.** A sentence of a `:def` that an implementation could get wrong is a requirement of its own. When rules split this way can meet on one input, order them so they cannot demand two results.
- **State what holds now.** Text that only makes sense against an earlier version ("no longer", "instead of", "nothing else") belongs in the pull request, not in the specification.
- Use RFC 2119 keywords in requirements only, short kebab-case ids, and the file's own style.
- Draft the cases for each requirement you open, with `:satisfy [:doc/id]`. They may fail until the unfold. If only a person can check it, say so.
- **Escalations:** when a requirement with a witness remains, add `[:settled "<the answer>"]`; the next unfold turns the witness into a case. When the requirement goes, or there is no witness, delete the file.

## 3. Check it

- `bb medl parse <file>` shows no `:error`, and every reference resolves.
- `bb corpus-index` runs, and every `:satisfy` names a requirement.
- `bb open` lists exactly what the person meant to open. A changed block opens every requirement that references it: say so when that happens.

## 4. Have it reviewed (`@workflow/spec-review`)

Give a fresh agent, with none of this conversation's context, this full brief, however many rounds have passed:

> Review this draft of a medl specification change; edit nothing. Read `workflow/workflow.medl` (Principles, Writing requirements) and the principles of every document the diff touches, then the diff (`git diff main -- spec/ test/corpus/ escalations/`, plus untracked files there) and the text around it. Report:
> - each place that breaks a principle or a writing rule;
> - each `:def` that still holds a rule;
> - any two requirements that demand different results on one input;
> - each requirement no conformance case could check;
> - each part of a requirement that no case needs: every case would still follow without it;
> - each case whose expected output does not follow from its requirement;
> - text that only makes sense against an earlier version.
>
> For each, give the location, what is wrong, a proposed fix, and whether the fix is clear or a decision for the person. For a decision, give a concrete medl input and what each option gives on it. Report nothing else.

Apply each clear fix you agree with and check again. Bring the rest to the person (`@workflow/spec-review-findings`).

## 5. Hand it over

- **Quote the draft; do not paraphrase it.** Give each requirement or definition verbatim, with added or contested text in bold and removed text struck through.
- **Show an example for every point:** which case needs each clause.
- **Make every decision concrete:** a small, complete medl input, what each option gives on it, and what the option does to documents that exist today. Check each claimed output against the draft and, where the parser already behaves that way, `bb medl parse`. Put the recommended option first and say why; never put the draft's current state first.
- Label each point uniquely across the discussion (6.1, 6.2), never restarting the count.

Do not print a commit message. Once the person approves, commit and offer to open the pull request, whose description says why the contract changed. `/unfold` comes next, in the same pull request or another.

Never change the implementation, stamps or inspections to make the specification work, and never add a requirement that enforces the principles themselves.
