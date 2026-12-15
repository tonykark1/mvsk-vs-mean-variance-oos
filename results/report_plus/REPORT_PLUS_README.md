# MVSK v18 report-plus scaffold

## Numerical credibility
- Primary MVSK episodes: 24000. Frozen production starts K=20. Minimum converged starts: 20/20; median: 20/20; share with all K converged: 100.00%.
- v18 selects only finite, feasible `convergence == 0` solutions. Production K=20 is frozen in advance and independently benchmarked against a 40-start reference on 27 fresh episodes excluded from both earlier numerical gates.

## What to report first
1. Primary MVSK-vs-MV inference with confidence intervals and multiplicity-adjusted p-values.
2. U-convergence: show whether estimates and precision stabilize by U=100.
3. Numerical correction impact: show how v18 differs from v17 rather than hiding the failed protocol.
4. Economic relevance: return, Sharpe, drawdown protection, turnover/cost and concentration together.
5. Mechanism: state-conditional edge, skew-vs-kurtosis ablations, information placebo and fourth-moment fragility.

## Interpretation cautions
- Free Yahoo/Wikipedia exact-PIT reconstruction is not CRSP-quality survivorship-free evidence.
- Repeated universe tracks improve cross-sectional coverage; they do not create independent market histories.
- Better in-sample optimizer utility does not guarantee better out-of-sample returns.
- Solver convergence is necessary for credibility but does not prove global optimality of a nonconvex objective.
