# MVSK v18 — deterministic-rescue smoke-to-full package

This package fixes the **17/20 convergence stop** that appeared only after the original 20-vs-40 gate and U=2 smoke test had passed.

The fix does **not** lower the `18/20` acceptance rule.

Instead, each of the 20 deterministic interior start families keeps its identity. If a primary SOLNP attempt fails to produce a finite, feasible `convergence == 0` solution, that same start family is deterministically polished from interior restart points:

1. the finite returned SOLNP iterate, projected and mixed 85% with 15% equal weight;
2. the original start mixed 90% / 10% with equal weight;
3. the original start mixed 75% / 25% with equal weight;
4. the original start mixed 50% / 50% with equal weight.

The first valid rescue replaces only that failed start family. There are still **20 production start families**, no non-converged solution may compete, and every production fit must still finish with **at least 18/20 valid solutions**.

## Why this is preferable to changing 18/20 to 17/20

The old full run failed because one difficult fit had 17 valid converged starts. Simply relaxing the rule after observing the failure would weaken the predeclared numerical standard. The rescue protocol instead tries to repair the numerical convergence problem while keeping the validity threshold and optimization objective unchanged.

It also does not simply expand every fit from 20 to 40 random starts. The rescue points are deterministic polishing attempts within the same failed start family, so extra compute is spent only when numerical convergence needs help.

## One command

Unzip under the existing project and run:

```r
setwd("C:/Users/tonyk/Desktop/work/gemi/mvsk_v18_final_rescue_smoke_to_full")
source("RUN_ALL.R")
```

## Automatic sequence

1. Built-in deterministic self-tests.
2. Fresh **20-vs-40 numerical saturation gate** under the rescue protocol.
3. **Known-failure replay gate**: replays the exact region where the previous full run stopped (3y/3m, period 1, N=100, U=46..50), requires the original `<18/20` primary-convergence failure class to be reproduced, requires rescue to restore `>=18/20`, and benchmarks that repaired K=20 solution against K=40.
4. Full **U=2 / B=199 / 1-placebo** integration smoke test.
5. Only if all three gates pass, launch **U=100 / B=5000 / 19-placebo** final experiment.
6. Standard report, extended `REPORT_PLUS`, and final audit.

The full output directory is intentionally new:

```text
C:/Users/tonyk/Desktop/work/gemi/mvsk_v18_FINAL_RESCUE
```

so no checkpoint from the failed pre-rescue run can be silently mixed with the corrected numerical protocol.

## Frozen production rules

- `K = 20` deterministic strictly interior start families.
- Only finite, feasible, `convergence == 0` solutions may compete.
- Deterministic rescue is attempted for every failed primary start family.
- Final minimum: `18/20` valid start families per production fit.
- 20-vs-40 material objective-gap threshold remains `1e-5`.
- No economic/statistical model coefficients, universe logic, transaction costs, bootstrap design, placebo count, portfolio sizes, or estimation/holding horizons are changed.

## New diagnostics

The solver audit now records both **primary** and **post-rescue** numerical health:

- `primary_convergence`
- `primary_valid_competitor`
- `rescue_attempts`
- `rescue_used`
- `rescue_kind`
- `rescue_path`
- final `convergence`
- final `valid_competitor`

The compact per-fit solver summaries additionally report:

- primary valid starts;
- final valid starts;
- failed primary starts;
- failed final starts;
- rescued start families;
- start families for which rescue was attempted.

`REPORT_PLUS` adds deterministic-rescue usage tables/figures and copies the known-failure replay evidence.

## What passing means

Passing supports the statement that the corrected numerical protocol is robust enough to run the expensive experiment under the tested conditions. It does **not** prove global optimality of the non-convex MVSK problem or publication-grade external validity of the free Yahoo/Wikipedia data.
