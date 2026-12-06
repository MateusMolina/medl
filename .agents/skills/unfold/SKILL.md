---
name: unfold
description: Unfold a medl specification - turn every open requirement (added, changed, removed, or opened by a changed block it references since its last unfolds) into conformance tests and implementation, escalate the ones the specification does not settle, and commit as an unfold. Use when the user says /unfold, after a spec commit, or asks to implement the specification or the open requirements.
argument-hint: "[--since <rev>] [requirement ids to start with]"
---

# /unfold: from approved requirements to tests and code

Every requirement in the committed specification is approved (`@workflow/spec-human`). Your job is to bring the conformance corpus and the implementation into line with it, and to hand back, with evidence, what the specification does not settle. This runs mostly without the person; they see the result and the escalations.

Read before starting: `spec/workflow.medl` (sections Traceability, Change kinds, Unfold, Escalation), `workflow.edn`, and the corpus runner (`test/medl/corpus_test.clj`) for the case shapes the corpus supports.

## 0. Preconditions

- `git status`: the `spec` area has no uncommitted changes. An uncommitted spec is not approved: stop and ask the person to commit it (via `/spec`).
- `git config core.hooksPath` is `.githooks`, so the commit will be checked.
- `bb test` passes before you start. If it does not, report it; do not fold unrelated repairs into the unfold.

## 1. The work list

`bb open --edn` gives the open requirements. Each is measured against its own last unfolds (`@workflow/last-unfold`), the unfolds that named it with none after them that did, which `:since` lists; after branches are merged a requirement can have one on each (`--since <rev>` measures every requirement against that one commit instead). Each is `:added`, `:changed`, `:removed`, `:ref` (opened by the changed block in `:via`, which a requirement, a definition, a table or a document can be), or `:escalated` (one of its last unfolds escalated it and no `spec` change has touched it since). For an escalated one, read the message of the unfold in `:since` (`git log -1 --format=%B <rev>`): it holds the witness and the reading that unfold followed. Nothing open means nothing to unfold: say so and stop.

## 2. For each open requirement

Handle `:removed` first, so you work in a smaller codebase.

- **Removed:** for each `:satisfy` entry pointing to a removed requirement, point it at the requirements that now ask what the case checks, or drop it when none does: a renamed, merged or split requirement keeps its cases this way (`@workflow/unfold-remove`). Delete every case left with no `:satisfy` entry, then delete implementation that only those cases needed.

- **Added, changed, or opened by a definition:**
  1. Read the requirement and every block it references. For `:ref`, read the old and new version of the block in `:via` (`git show <since>:<file>`, for each unfold in `:since`) and decide whether the requirement's meaning changed.
  2. Start from the `Cases:` list in the body of the spec commit that opened it (`git log --format=%B <since>..HEAD -- <spec files>`), if it has one: those are the cases the person saw. Write each one, in whatever shape fits; a case you change or leave out, say why in the commit. A listed case that contradicts the requirement's text follows the text: name it in the commit.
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
  6. For a changed requirement, check every case that already satisfies it (`bb index` shows the `:satisfy` relations) against the new text, and update or delete what no longer matches (`@workflow/unfold-complete`).
  7. An earlier escalation with a witness that a `spec` change has since resolved: leave a case built on that witness, expecting the result the resolution settles (`@workflow/esc-resolve`).

A case that contradicts the text of a requirement it satisfies is wrong, whichever requirement is open: correct or delete it, and name the case and the requirement in the commit (`@workflow/unfold-test-wrong`). Never keep a case to defend a reading its requirement does not state.

## 3. When to stop and escalate

Escalate only with evidence. Without it, the problem is the implementation's and you keep working.

- **Underspecified** (`@workflow/esc-underspecified`): you can describe two implementations that both satisfy the requirement and an input on which they differ. That input and the two readings are the witness. Escalate it, and you may carry on under one reading, naming it: the requirement stays open, so its cases are a proposal the person confirms or overturns with a `spec` change. Choose the reading that keeps the most of the specification's principles and the least special-casing.
- **Inconsistent** (`@workflow/esc-inconsistent`): a case satisfying another requirement fails. Treat it as an implementation defect, unless the case contradicts that requirement (then it is a wrong case, above), or you can produce an input on which the two requirements demand different results. With that witness, stop work on both and escalate them.
- **Not checkable by a test:** no conformance case can check the requirement (it constrains people or agents rather than an interface). This is not an escalation: do what implementing it takes (code, skill text, documentation), then list it under `to inspect:` in the commit with one line on what the person should check. Only a person can write the `:inspection` that covers it (`@workflow/inspection`); do not write it for them, and do not write a test that only pretends to check it.
- **Budget** (`@workflow/esc-budget`): use `:unfold-budget` from `workflow.edn` if present, else 5 implement-and-test rounds per requirement. When it runs out, escalate with what you tried and which cases still fail.

Record each escalation in the unfold's commit (`@workflow/esc-record`): the requirements involved, the witness (input, readings, the result each reading gives), and the reading you followed, if any. The history is the record: the requirement stays open, and the next session finds the witness in your commit through `bb open`.

An issue is optional. When the session ends with escalations the person has not settled, offer to draft them as issues (title `escalation: @doc/id <one line>`, the same body); file them with `gh issue create` once they agree.

## 4. Finish

- `bb test` passes, and so does `bb impl-test` (the tests of every part you touched).
- `bb trace`: no violation for the requirements you unfolded. Report the remaining violations (other requirements, orphan cases) without fixing them in this unfold.
- Every open requirement is either unfolded or escalated (`@workflow/unfold-names`).

## 5. Commit

Commit tests, implementation and free files (runner, tooling) together; never files in the `spec` or `inspection` area (`@workflow/kind-unfold`). Name every open requirement in the message as an `@doc/id` reference (`@workflow/desc-names`); the hook rejects an unfold that misses one. A reference in inline code names nothing. List them under the labels below, so the person reads at a glance what happened to each:

```
unfold(<scope>): <what>

<body: what changed; for each escalation, the witness and the reading followed;
each wrong case corrected, with the requirement it contradicted>

unfolded: @doc/a @doc/b
to inspect: @doc/e (check that …)
escalated: @doc/c (underspecified, reading 1 followed; witness above)
escalated: @doc/d (inconsistent with @doc/c; witness above)
```

`bb open` reads the escalated requirements from each requirement's last unfolds: every reference on a line that starts with `escalated:`, and nothing else (`@workflow/desc-escalated`). So start each such line with the label, at its first character, and repeat the label for a further line: an indented line after it escalates nothing. Put on those lines only the requirements you escalate; a requirement you mention in a note there, such as the other party of an inconsistency, is escalated too. That is what `@workflow/esc-record` asks for an inconsistency: both requirements involved.

Never bypass the hook with `--no-verify`. If the hook rejects the commit, fix the cause.

## Report to the person

What was unfolded, what awaits the person's inspection and what to check, what was escalated and why (with the witnesses and the reading followed), what `bb trace` still reports, and any code you removed.
