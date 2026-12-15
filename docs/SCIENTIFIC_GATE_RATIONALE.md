# Scientific rationale for the final 20-vs-40 gate

## What failed before

The original v17 multistart procedure attempted eight SOLNP starts, but seven random starts were usually boundary-heavy and frequently nonconvergent. A repaired interior-start audit proved that this could change the selected MVSK optimum.

The first corrected gate then showed that eight good starts were still not always enough: best-of-20 beat best-of-8 by as much as 5.03287e-05.

The adaptive gate selected K=12 on its calibration set, but the frozen K=12 failed on one independent holdout episode: best-of-20 improved utility by 5.416484e-05. This is evidence that the calibration set alone understated the tail risk of missing a better basin.

## Why 20 vs 40

K=20 is now a fixed production candidate, not something selected on the next validation sample. The reference search is doubled to K=40 and evaluated on 27 episodes not used by either earlier gate.

The first 20 starts are an exact prefix of the 40-start reference. This makes the comparison especially clean: any improvement after start 20 is literally additional search depth, not a different random experiment.

## Why >=18/20 and >=36/40 rather than requiring every start

A multistart procedure does not require every attempted nonlinear solve to converge. It requires enough valid independent searches, honest exclusion of invalid solutions, and stability of the selected optimum.

The earlier 19/20 holdout result showed that requiring 100% convergence can turn one isolated solver failure into an automatic rejection even when the multistart search remains numerically rich. The final rule therefore requires at least 90% valid starts:

- production: >=18/20;
- reference: >=36/40.

Every failure is still logged. Nonconverged solutions are never eligible to win.

## What a PASS supports

A PASS supports the statement that the K=20 production search is empirically saturated relative to K=40 under this predeclared, fresh, stratified numerical stress test.

It does not prove global optimality. Nonconvex global optimality would require a substantially stronger mathematical or global-optimization argument.

## Why the U=2 smoke test still matters

The numerical gate isolates optimizer behavior conditional on reconstructed episode states. The U=2 smoke test then verifies the actual sequential experiment: changing portfolio states, persistent universes, costs, checkpointing, inference, placebos and report generation.

Only both together authorize U=100.
