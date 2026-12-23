# medl

medl is specified in medl: the requirements in `spec/` are the contract, and everything else is checked against it.

- `workflow/workflow.medl` says how a change is made and what it must pass. Read it before changing anything.
- `workflow.edn` says which files each area holds. `bb tasks` lists the commands.
- `CONTRIBUTING.md` says which contributions are open to people outside the project.

## Which skill

| You want to | Skill |
|---|---|
| change what medl should do | `spec` |
| implement what the specification already says | `unfold` |
| correct behaviour that breaks a requirement | `fix` |
| find what the tests miss | `audit` |
| choose what to work on | `triage` |
| do everything that needs no person | `exhaust` |

They are in `.agents/skills/`. A change to `docs/`, a tool, a skill or CI needs none.

## Rules

- Work on a branch. It lands as a pull request or merged directly into `main`. Commit messages are free.
- Never decide the contract alone: a change to `spec/`, `test/inspections.medl` or `escalations/` is a person's decision. Merge or push to `main` only when the maintainer says so.
- Before you hand work over, run `bb test`, `bb impl-test` and `bb trace`. Before you push a direct merge, also run `bb check-change --base origin/main` and `bb check-merge-result --base origin/main` on it.
- Never bypass a hook with `--no-verify`.
