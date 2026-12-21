# Reproducing the Workflow Scalability Study

> The study measured the workflow as of commit `7447fc2`, before declared kinds were dropped. Run it there: `git worktree add ../medl-study 7447fc2 && cd ../medl-study`.

All simulations build synthetic git repositories under `target/sim/` (gitignored) and run the real workflow checks from `tools/medl/workflow.clj` against them. No files under `spec/`, `test/`, `escalations/`, `src/`, `workflow/`, `workflow.edn`, or `tools/medl/` are modified.

## 1. Deterministic Fault Scenarios (S1–S17)

```sh
bb sim-workflow --scenarios --out docs/workflow-scalability/results.edn
```

Runs S1–S17 in ~25s and writes structured results (setup, expected, observed, verbatim report lines, and classification) to `docs/workflow-scalability/results.edn`.

## 2. Parallel Stochastic Growth Sweep (Resumable)

Generate the run plan and fan out across worker processes with `xargs`:

```sh
bb sim-workflow --plan \
  --seeds 42,43 \
  --concurrency 1,4,16 \
  --policies merge,squash,rebase,queue \
  --prs 55 \
  | xargs -P 6 -L 1 bb sim-workflow
```

- Each invocation runs one `(seed, concurrency, policy, prs)` combination in its own scratch repository `target/sim/sweep-s<S>-c<C>-<P>`.
- Completed runs are appended atomically (OS `FileChannel` lock), **one EDN map per line**, to `docs/workflow-scalability/sweep.edn` (override with `--out <path>`).
- **Resume:** re-running the same pipeline skips any `(seed, concurrency, policy, prs)` already recorded in `--out` and exits 0.
- To run detached in the background:

```sh
nohup sh -c 'bb sim-workflow --plan --seeds 42,43 --concurrency 1,4,16 --policies merge,squash,rebase,queue --prs 55 | xargs -P 6 -L 1 bb sim-workflow' \
  > target/sim/sweep.log 2>&1 &
```

## 3. Single Run & Sizing Estimate

Run a single combination directly:

```sh
bb sim-workflow --run --seed 42 --concurrency 4 --policy queue --prs 15 --out target/sim/estimate.edn
```

Measured reference (`--seed 42 --concurrency 4 --policy queue --prs 15`, growing 21 -> 155 reqs):
- Wall time: **27.1s** (`13/15` PRs merged, **2.09s / merged PR**).
- Note that `check-change` and `check-complete` scale roughly linearly with requirement count (~0.4s -> ~2.0s as a repo grows from 20 to 300+ reqs), so a 55-PR run takes ~60–170s sequentially; with `xargs -P 6`, 24 runs (2 seeds × 3 concurrencies × 4 policies) finish in roughly 6–10 minutes wall clock.

## 4. Reading `sweep.edn`

`docs/workflow-scalability/sweep.edn` holds one EDN map per line:

```sh
bb -e '(require (quote [clojure.edn :as edn]) (quote [clojure.string :as str]))
(def runs (mapv edn/read-string (remove str/blank? (str/split-lines (slurp "docs/workflow-scalability/sweep.edn")))))
(println "runs:" (count runs))'
```
