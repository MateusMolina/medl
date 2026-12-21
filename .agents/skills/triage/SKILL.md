---
name: triage
description: Triage a medl project's backlog - scan the open issues (gh) and the requirements still open since their last unfolds, sort each into what an agent can fix now, what needs a person's spec session, and what is already done, group the spec work into sessions that share one abstraction, and agree with the person on the goal of the next /spec session. Changes nothing. Use when the user says /triage, asks what to work on next, or wants to plan a spec session from the issues.
argument-hint: "[issue numbers or a label to narrow the scan]"
---

# /triage: from the backlog to the next session's goal

The backlog is the open issues plus the requirements still open since their last unfolds. Each item ends in one of the workflow's usual change shapes (`workflow/workflow.medl`, What a change touches): a fix an agent can make alone, a spec change a person (owner) leads and approves (`@workflow/approval`), or an unfold of what is already in `spec/`. Triage sorts the backlog that way and helps the person choose one goal for their next `/spec` session. It reads; it never edits, commits, comments on, labels or closes anything without the person's agreement.

Read before starting: `workflow/workflow.medl` (Principles, What a change touches, Escalation) and `workflow.edn`.

## Steps

1. **Collect the backlog.**
   - `gh issue list --state open --limit 200 --json number,title,labels,updatedAt`, narrowed to the issues or label given as argument. Then `gh issue view <n> --comments` for each, to read the report and what was said since.
   - `bb open --edn`: the open requirements from the working tree. An `:escalated` one may have no issue; its witness lives in its `:escalation` block in the `escalation` area (`escalations/*.medl`). Any other open requirement (including `:settled`) means work waits for an unfold.
   - `bb trace`: requirements no test or inspection covers.
   - `git log --oneline` since each issue was opened, for commits that name it (`#<n>`) or the requirements it concerns.

2. **Sort each item** by the change it needs. Find the requirements it concerns first (`bb index`, grep `[:req` and `[:def` in the `spec` area): the sorting rests on what the specification says, not on the issue's title or label.
   - **fix:** a requirement clearly demands the expected behaviour and the implementation does not deliver it (`@workflow/fix-names`, `@workflow/fix-test`). Note the requirement and the smallest input that shows the bug; reproduce it when that is cheap. An agent can take these with `/fix`, without the person.
   - **unfold:** the specification already settles it and only the tests and implementation lag: a requirement left open, or an escalation that a later spec change resolved (`@workflow/esc-resolve`). `/unfold` takes these.
   - **spec:** no requirement covers the behaviour, a requirement allows two readings (an underspecified one, with a witness), two requirements contradict each other, a feature or a rewrite of the specification, a requirement no test can check, or a rule that only a `:def` states (definitions define, requirements require: `workflow/workflow.medl`, Principles), which has to become a requirement before a fix can name it. These need the person, in a `/spec` session.
   - **done:** a later commit resolved it, or it duplicates another item. Propose closing it, naming the commit or the duplicate.
   - **unclear:** you cannot tell what is wanted, or reproduce it. Write the question that would settle it.

   When an item could be read as a fix or as a spec change, it is a spec change: a fix needs a requirement that clearly demands the expected output.

3. **Group the spec work into sessions.** One session is one `spec` commit, and it should keep the specification one consistent abstraction (Principles). Put items together when:
   - one general rule would settle them all: the abstraction over the use case. This is the strongest reason, and the session's goal is that rule.
   - they touch the same requirements or definitions, or the same document, so that splitting them would open the same requirements twice;
   - one only makes sense after the other: then it is one session, or two in order, and say which.

   Keep apart what shares only a topic. A session the person cannot settle in one sitting is too big: split it at the boundary where the fewest requirements are shared.

4. **Write a goal for each session:** the rule it decides, as one sentence a person can say yes or no to, not a list of tickets. With it:
   - the issues and escalated requirements it settles (`#n`, `@doc/id`) and their witnesses;
   - the requirements and definitions it will likely touch, and what it could remove or generalize instead of adding (via negativa);
   - the questions the person will have to decide, such as the two readings of an underspecified requirement;
   - the fixes it unblocks, and the fix items whose code it would change (fix those after the session, not before).

5. **Present the triage** to the person, short and in this order:
   - the agent's queue: fix and unfold items, each with its requirement. Offer to start them now; they do not need the person. A pending unfold comes first: `/spec` opens requirements on top of the ones already waiting.
   - the candidate sessions, ranked, with your recommendation first. Rank by what the person's time unblocks: escalations (an unfold is waiting on them), fixes the session unblocks, then age and size.
   - the done and unclear items, with the close or the question you propose.

6. **Agree on the goal.** Let the person choose a session, merge two, or reword the goal; challenge a goal that is a list of cases rather than a rule. Hand over the agreed goal as the `/spec` invocation, ready to run:

   ```
   /spec <goal> (#n, #m, @doc/id)
   ```

   The goal stays in the conversation: triage writes no plan file.

7. **Act only on agreement.** Each of these is outward-facing or starts other work; do it only for the items the person approves: closing an issue as done (`gh issue close <n> --comment "<commit or duplicate>"`), asking a reporter the question for an unclear item, filing an issue for an escalation that has none, starting `/fix` or `/unfold` on the agent's queue.

## Do not

- edit the specification, tests or implementation; triage changes nothing in the tree
- call an item a fix without naming the requirement it breaks
- comment on, label, close or file issues without the person's agreement
- start `/spec` for the person: the person leads a spec change and approves it
