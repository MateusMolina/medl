---
name: audit
description: Audit how well a medl project's conformance corpus pins down its implementation - run traceability, the specification lint and the full mutation suite (bb mutate), sort every surviving mutant into a corpus gap, an underspecified requirement (a witness), code no requirement asks for, or an equivalent mutant, and hand each to the change that resolves it. Changes nothing. Use when the user says /audit, asks for a full report on the corpus or the implementation, or asks what the tests miss.
argument-hint: "[file … | --since <rev>]"
---

# /audit: what the corpus does not pin down

`bb trace` shows that every requirement has a test that claims to check it (`@workflow/trace-covered`). It does not show that the test would notice if the implementation broke that requirement. The audit measures that: `bb mutate` changes the implementation one small edit at a time and runs the conformance corpus alone, since only the corpus counts towards coverage. A mutant the corpus does not notice is a finding, and every finding ends in one of the workflow's change shapes (`workflow/workflow.medl`, What a change touches).

The audit reads; it never edits, commits or files anything without the person's agreement.

Read before starting: `workflow/workflow.medl` (Principles, Traceability, What a change touches, Escalation), `workflow.edn`, and the header of `tools/mutate.clj` for what each outcome means.

## Steps

1. **Run the checks.**
   - `bb test`: the audit needs a green suite; stop and report if it is not.
   - `bb trace`: uncovered requirements, orphan tests, and the specification lint.
   - `bb mutate --edn <scratch>/mutants.edn [file … | --since <rev>]`: with no argument, every file under `src/` (several minutes; run it in the background). Keep the EDN: every later step reads it, not the printed report.

2. **Sort each surviving mutant.** Read the mutated form in the source, and the requirements the report lists for the cases that reach it. For an `:unreached` mutant, find the requirements of the code's callers (`bb index`, grep `[:req` in the `spec` area). Then decide, in this order:
   - **equivalent:** the mutant computes the same result as the original on every input the code can receive, such as `<` against `<=` on a bound no index reaches, or `str/trim` against `str/triml` on text that never has trailing space. Say briefly why it is equivalent; it is a candidate for `tools/equivalent-mutants.edn` (its key from the EDN, `:file :fn :desc :form :nth`, and a `:why`), which later runs skip. A mutant that only an error's message tells apart from the original ("error either way") is equivalent.
   - **corpus gap:** a requirement demands a result the mutant changes. Write the smallest input on which the two differ, the requirement, and the output it demands. When the original is right this is a case for a test change (touching only `test`); when the original is wrong too, it is a `/fix`.
   - **witness:** the mutant changes a result people would care about, and no requirement decides between the two results. The input is a witness of an underspecified requirement (`@workflow/esc-underspecified`), or of a missing one; it goes to `/spec`. A mutant that survives in code a rule held only in a `:def` asks for is a witness of a missing requirement too: the rule is covered only through the requirements that reference the definition, so name the definition and propose the requirement it should become.
   - **unrequired code:** the mutant changes a result no requirement and no person cares about, such as diagnostic severity the specification never mentions. Removing the code, or simplifying it, is a `refactor` (Principles: remove before adding). Propose it; do not do it.

   A `catch` that swallows an error hides mutants behind it: note such forms once rather than sorting each mutant they hide.

   When a mutant could be sorted as a corpus gap or as a witness, it is a witness: a gap needs a requirement that clearly demands the output.

3. **Group the findings.** Mutants of one form, or one boundary, are usually one finding with one input. Group corpus gaps by requirement and witnesses by the question a person would have to settle, as `/triage` groups spec work into sessions.

4. **Report** to the person, short and in this order:
   - the scores: killed, reached and survived, unreached, per file;
   - the corpus gaps, each with its requirement, its input and the expected output: the agent's queue, which needs no person;
   - the witnesses, each with the two results it separates and the requirement it concerns, ready for `/spec`;
   - the unrequired code, as proposed `refactor`s;
   - the equivalent mutants, counted, with one line for each pattern, and the entries of `tools/equivalent-mutants.edn` that `bb mutate` reported stale.

   For a full audit, offer the report as a page the person can share.

5. **Act only on agreement.** Writing the cases (a `test` change when nothing fails, `/fix` when one does), starting `/spec` on a witness, removing code, or recording equivalent mutants are each separate changes; start them only for the findings the person approves. If a `test` or `fix` change modifies the digest of or removes an existing test of a remaining requirement, name the test id (as `bb corpus-index` prints it), a requirement `@doc/id` it satisfies, and the expected vs required outputs in the commit message (`@workflow/test-change-named`). After writing cases, rerun `bb mutate` on the touched files and confirm the mutants they target are killed and no killed mutant survives.

## Do not

- treat the score as a target: a corpus that kills every mutant by checking what no requirement asks for defends readings the specification does not state (`@workflow/unfold-test-wrong`);
- write a case without a requirement that demands its output;
- edit the specification, tests or implementation during the audit.
