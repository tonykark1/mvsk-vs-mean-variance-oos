# MVSK v19: structured (single-factor) higher-moment estimator. Frozen spec

Locked 2026-12-05, before any v19 output exists. Everything below is fixed. Nothing is tuned after the results are seen.

## Question
The v18 study found no out-of-sample gain from MVSK when skewness and kurtosis are estimated from sample moments, with shrinkage applied. The literature often uses *structured* co-moment estimators. Does MVSK beat MV when its higher moments come from a single-factor model instead?

## The one change from v18
Only the higher-moment evaluator changes. μ, Σ, the shrinkage factor (`hm_eta = T/(T+500)`), ξ = 2, the objective, costs, constraints, universes, designs, inference and the solver protocol are all identical to v18.

**Factor.** f_t is the equal-weighted mean daily return of every stock in the eligible point-in-time population at that rebalance cutoff (the same population the universes are drawn from), over the training window only, so there is no look-ahead.

**Model.** r_it = a_i + β_i f_t + e_it, fitted by OLS on the training window. The residuals are assumed independent of the factor and of each other. All moments are sample central moments (divisor T).

**Portfolio moments** for weights w, with β_p = Σ w_i β_i and A = Σ w_i² σ²_ei:
- m2 = β_p² m2_f + A
- m3 = β_p³ m3_f + Σ w_i³ m3_ei
- m4 = β_p⁴ m4_f + 6 β_p² m2_f A + Σ w_i⁴ m4_ei + 3 (A² − Σ w_i⁴ σ⁴_ei)

From these: skew = m3 / m2^1.5 and excess kurtosis = m4 / m2² − 3. Both are then multiplied by `hm_eta`, as in v18.

(This is the standard single-factor structured co-moment estimator, cf. Martellini & Ziemann 2010, RFS. The citation is to be verified.)

## Hypotheses (same 27 primary tests as v18)
- MVSK_factor − MV on return, Sharpe and drawdown, for 3 designs × N ∈ {20, 50, 100}. Paired hierarchical bootstrap with B = 5,000, Holm-adjusted within family and globally.
- **Placebo:** permute the asset labels of the factor-model parameters (β_i, σ²_ei, m3_ei, m4_ei). μ, Σ and the factor's own moments stay fixed. Run at 5y/6m, N = 50, with 19 placebos.
- **Secondary (exploratory, not part of the primary family):** MVSK_factor − MVSK_sample (v18) on the identical universes. Universe seeds don't depend on the output folder, so the episodes pair one-to-one.

## Numerical protocol (unchanged from v18)
- K = 20 strictly interior deterministic starts, at least 18 of 20 valid, deterministic rescue, no fallbacks.
- **20-vs-40 gate:** same 27 fresh episodes, 10⁻⁵ materiality, and MV-by-SOLNP checked against an exact QP.
- **Pilot:** U = 2, B = 199, before the full run.
- **Known-failure replay: omitted.** It replays a failure that is specific to the v18 *sample* estimator. Rescue stays enabled and the 18/20 rule stays as it was.

## Naming caveat
Model columns keep their v18 names (`MVSK_EMP_XI2`, `MVS_EMP_XI2`, `MVK_EMP_XI2`) so that the report code runs unchanged. In v19 these columns use the **factor** estimator.

## Status
This uses the same free data as v18 (`FREE_DATA_APPROXIMATION_NOT_PAPER_GRADE`). Outputs are written under `gemi\mvsk_v19_FACTOR\`.
