# medl skills for Claude Code

Four skills that run the specification workflow of `spec/workflow.medl`:

| skill | for | commits |
|---|---|---|
| `/medl:spec` | shaping a change to the specification with a person | never: the person's commit is the approval |
| `/medl:deflate` | turning open requirements into conformance tests and implementation | `deflate: …` |
| `/medl:fix` | fixing a bug against the requirement it breaks | `fix: … @doc/id` |
| `/medl:report` | turning a medl problem met in another project into an issue | never: files an issue after asking |

Install from Claude Code:

```
/plugin marketplace add MateusMolina/medl
/plugin install medl@medl
```

A local checkout works too: `/plugin marketplace add <path-to-medl>`.

Requirements that no test can check are covered by a person's `:inspection`
blocks, committed as `inspect: …`; no skill writes them.

The skills expect a project with a `workflow.edn` at its root and the `medl`
commands `open`, `trace`, `index` and `check-commit` (see `bb medl`).
