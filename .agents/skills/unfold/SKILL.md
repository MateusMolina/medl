---
name: unfold
description: Unfold a medl specification - turn open requirements (all of them, or a chosen subset) into conformance tests, implementation and stamps, and record what the text does not settle as escalations. Use when the user says /unfold, after a spec change, or asks to implement the specification or the open requirements.
argument-hint: "[@doc/id ...]"
---

# /unfold: from agreed requirements to tests, code and stamps

Every requirement in `spec/` is agreed. Bring the corpus, the implementation and the stamps into line with it, and hand back, with evidence, what it does not settle.

Read first: `workflow/workflow.medl` (Changes, Unfold, Escalation), `workflow.edn`, and `test/medl/corpus_test.clj` for the case shapes.

## 1. Start

- Work on a branch. `spec/` has no uncommitted changes: a draft is not agreed, so hand it to `/spec`.
- `bb test`: only tests of open requirements may fail. If another fails, report it; do not repair it here.
- `bb open --edn` is the work list. Take the `@doc/id`s the user named, else everything except `:escalated`. Nothing left means nothing to unfold: say so and stop.

## 2. Handle each requirement, removed ones first

**Removed.** Drop its stamp (`bb stamp @doc/old`). Point each case that satisfied it at the requirements that now ask what the case checks, or drop the relation (`@workflow/unfold-remove`). Delete cases left with no `:satisfy`, and code only they needed. Leave `test/inspections.medl` alone.

**Any other:**

1. Read the requirement and every block it references. If it is `:settled`, read its file in `escalations/`: the witness and the person's answer.
2. Start from the cases already in `test/corpus/`: the ones that came with the spec change were approved with it. For a changed requirement, check each existing case against the new text.
3. **Hunt the edge cases** its wording points at:
   - each condition both ways;
   - each quantifier with none, one and several;
   - each "only" or "other than" with an input that tempts a wrong answer;
   - each input that two requirements both apply to;
   - the witnesses of its earlier escalations.

   An edge case whose output the text does not settle is a witness: escalate it, do not guess.
4. Write the cases as data, each with `:satisfy [:doc/id]` (or a `satisfy.edn` in a directory case). Run them and see them fail for the reason the requirement gives. A new interface may need a new case shape in the corpus runner; a Clojure test never replaces a case.
5. Implement until they pass. Prefer the general rule over a special case, and delete what the change makes unnecessary. Add an implementation test for code no case can reach.
6. For a settled escalation, leave a case built on its witness, then delete its file (`@workflow/esc-witness-test`).
7. After the last test edit, `bb stamp @doc/id ...` (or `--all` when you unfolded everything open).

A case that contradicts its requirement is wrong: correct or delete it (`@workflow/unfold-test-wrong`). A case that agrees with its requirement stays as it is.

## 3. When the specification is at fault

Escalate only with evidence; without it, the implementation is wrong and you keep working.

- **Underspecified:** two implementations satisfy the text and differ on an input. Escalate with that witness. You may carry on under the reading that keeps most of the principles with the least special-casing.
- **Inconsistent:** two requirements demand different results on one input. Stop work on both and escalate.
- **Five rounds** did not settle it: escalate, saying what you tried and which cases still fail.
- **No case can check it:** not an escalation. Do what it asks, stamp it, and tell the person what to inspect. Only a person writes an inspection.

One file per escalation, `escalations/esc-<short-name>.medl`:

```medl
[:escalation [#esc-<short-name>]
  [:escalates @doc/r1 @doc/r2]
  "Witness: <input>. Reading 1 (followed): <result>. Reading 2: <result>."]
```

Do not stamp an escalated requirement, and remove its stamp if it has one. Never edit or remove an unsettled escalation: answering it is a maintainer's call.

## 4. Finish

- `bb test`, `bb impl-test` and `bb trace` pass for what you unfolded, and `bb open` lists only what you left or escalated.
- Commit on the branch, touching neither `spec/` nor `test/inspections.medl`. Offer to open the pull request.

Report what was unfolded, each escalation with its witness and readings, what a person should inspect, each existing case you changed and why, any part of `impl` without tests, and what is still open.
