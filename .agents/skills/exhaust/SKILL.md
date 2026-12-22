---
name: exhaust
description: Run every change an agent can make in a medl project without a person, until none is left - unfold the open requirements, fix what breaks a requirement, add the cases bb mutate finds missing, and refactor away code that changes nothing - round after round; then report what only a person can take on (spec changes, inspections, escalations, decisions). Use when the user says /exhaust, or asks to run all possible unfolds, fixes, tests and refactors.
argument-hint: "[--since <rev>]"
---

# /exhaust: everything that needs no person

Runs `/unfold`, `/fix` and the action half of `/audit` in a loop until a round commits nothing. Each change follows its own skill, in `.agents/skills/`; this one only decides the order and when to stop.

## Start

- Work on one branch. `spec/` and `test/inspections.medl` have no uncommitted changes; leave other uncommitted files alone.
- `bb test`: only tests of open requirements may fail. Any other failure is the first item: a `/fix` when a requirement demands what fails, else stop and report it.
- The base is `--since`, or `HEAD`.

## A round

In this order, one commit per change, with `bb test` and `bb trace` no worse after each:

1. **Unfold** what `bb open --edn` lists, other than `:escalated`.
2. **Fix** each violation seen so far: defects an unfold left, failures of the generative tests and other checks, and what you noticed while working. One that no requirement clearly decides is a witness for the report.
3. **Test.** `bb mutate --since <base> --edn <scratch>/mutants.edn`, in the background when long. Sort the mutants as `/audit` does. Write the cases for each corpus gap and confirm they kill their mutants. Record equivalent mutants in `tools/equivalent-mutants.edn`, and drop its stale entries. A gap where the implementation is wrong goes back to 2.
4. **Refactor** an equivalent mutant's form away when a simpler one does the same. Removing code that changes a result is the person's call.

Drop an item after five failed rounds (in an unfold, escalate it). Do not take a design decision the person has not taken, such as a new dependency: report it with its options, each shown on a concrete input.

## Report

- the commits: kind, hash, and the requirement each concerns;
- what waits on a person: escalations with their witnesses, witnesses and missing requirements for `/spec`, requirements only an inspection can cover, code to remove, decisions;
- known limits.

Offer to open the pull request and to file issues; do neither, nor push, without agreement. Never change `spec/` or write an inspection.
