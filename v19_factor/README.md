# v19 follow-up: MVSK with a structured (single-factor) higher-moment estimator

*Results generated 2026-12-16 by `scripts/fill_v19_results.R`. Run status: `COMPLETE FREE_DATA_APPROXIMATION_NOT_PAPER_GRADE`.*

## Why this follow-up

v18 found no out-of-sample gain from MVSK when skewness and kurtosis come from (shrunk) sample moments. A common reply is that sample co-moments are too noisy and that the published MVSK gains use *structured* estimators. v19 tests that directly. It changes one thing, the higher-moment estimator, which becomes a single-factor model. Everything else is held fixed: data, universes, designs, objective, constraints, costs, inference and solver protocol. The specification was frozen on 2026-12-05, before any v19 output existed: [`FROZEN_SPEC_v19.md`](FROZEN_SPEC_v19.md).

**Estimator.** Each stock is regressed on an equal-weighted point-in-time market factor over the training window: r_it = a_i + β_i f_t + e_it. Portfolio skewness and kurtosis then follow from β, the factor's own moments and the residual moments. Residuals are assumed independent, which removes almost all of the N³ and N⁴ co-moment parameters that make sample estimates noisy.

## Answer

**No.** With single-factor higher moments, MVSK still trails MV in all 9 cells on both mean return (−0.6 to −2.3 pp a year) and Sharpe (−0.06 to −0.21), and none of the 27 primary tests is significant after global Holm adjustment. The structured estimator mainly moves MVSK closer to MV on drawdown: the gap shrinks from −0.14…−0.85 pp in v18 to −0.01…−0.50 pp. It does not add return.

## Primary result: MVSK (factor) − MV

MVSK − MV per holding episode, averaged over 100 universes. Return and Sharpe are annualised within each episode. Drawdown = −(max drawdown), so a negative value means MVSK fell further. p_global is Holm-adjusted across all 27 primary tests. The last column repeats the v18 (sample-moment) drawdown difference for comparison.

| Design | N | Return | p_global | Sharpe | p_global | Drawdown | p_global | v18 drawdown |
|---|---|---|---|---|---|---|---|---|
| 3y train / 3m hold | 20 | -0.58 pp | 1.00 | -0.056 | 0.40 | -0.05 pp | 1.00 | -0.29 pp |
| 3y train / 3m hold | 50 | -1.71 pp | 0.77 | -0.115 | 0.054 | -0.05 pp | 1.00 | -0.18 pp |
| 3y train / 3m hold | 100 | -1.93 pp | 0.50 | -0.128 | 0.078 | -0.06 pp | 1.00 | -0.14 pp |
| 5y train / 6m hold | 20 | -0.73 pp | 1.00 | -0.083 | 0.76 | -0.04 pp | 1.00 | -0.71 pp |
| 5y train / 6m hold | 50 | -1.25 pp | 1.00 | -0.134 | 1.00 | -0.08 pp | 1.00 | -0.49 pp |
| 5y train / 6m hold | 100 | -2.34 pp | 1.00 | -0.213 | 0.38 | -0.31 pp | 1.00 | -0.69 pp |
| 5y train / 12m hold | 20 | -0.66 pp | 1.00 | -0.075 | 1.00 | -0.01 pp | 1.00 | -0.76 pp |
| 5y train / 12m hold | 50 | -1.21 pp | 1.00 | -0.119 | 1.00 | -0.17 pp | 1.00 | -0.62 pp |
| 5y train / 12m hold | 100 | -1.58 pp | 1.00 | -0.149 | 1.00 | -0.50 pp | 1.00 | -0.85 pp |

MVSK had a higher mean return in **0 of 9** cells, a higher Sharpe ratio in **0 of 9**, and a deeper drawdown in **9 of 9**. Significant after global Holm adjustment: none of the 27 primary tests is significant after global Holm adjustment.

Source: [`results/report/tables/Table_2_primary_MVSK_vs_MV.csv`](results/report/tables/Table_2_primary_MVSK_vs_MV.csv).

## Information placebo (5y/6m, N = 50)

The asset labels of the factor-model parameters (β, residual variance, skewness and kurtosis) are shuffled 19 times, keeping μ, Σ and the factor's moments fixed. If the real estimates carry information, real MVSK should beat the placebos.

| Metric | Real − mean placebo | 95% interval | p | p_holm |
|---|---|---|---|---|
| Return | -1.80 pp | [-4.35 pp, +0.59 pp] | 0.16 | 0.31 |
| Sharpe | -0.119 | [-0.252, +0.009] | 0.076 | 0.23 |
| Drawdown | +0.11 pp | [-0.33 pp, +0.57 pp] | 0.63 | 0.63 |

No. Real factor moments do no better than label-shuffled ones: the return and Sharpe differences point the wrong way and drawdown is a wash. None of the three is significant (p_holm ≥ 0.23), so the estimated factor exposures carry no exploitable out-of-sample information at this horizon.

## Secondary (exploratory): factor estimator vs sample estimator

This is the direct question: on the **same** episodes, does MVSK with factor moments do better than MVSK with sample moments (v18)? The two runs pair episode by episode, because universe seeds do not depend on the output folder. Pairing check on 24,000 episodes: pass. The episode keys match exactly, and equal weight, which ignores higher moments, gives identical results in both runs. Inference reuses the v19 bootstrap draws. Holm is applied across these 27 tests, separately from the primary family.

| Design | N | Metric | Factor − sample | 95% interval | p_holm | Episode correlation |
|---|---|---|---|---|---|---|
| 3y train / 3m hold | 20 | Return | -1.01 pp | [-3.19 pp, +0.91 pp] | 1.00 | 0.15 |
| 3y train / 3m hold | 20 | Sharpe | -0.005 | [-0.085, +0.076] | 1.00 | 0.14 |
| 3y train / 3m hold | 20 | Drawdown | +0.23 pp | [+0.09 pp, +0.38 pp] | 0.073 | 0.22 |
| 3y train / 3m hold | 50 | Return | -1.27 pp | [-3.78 pp, +0.76 pp] | 1.00 | 0.16 |
| 3y train / 3m hold | 50 | Sharpe | -0.048 | [-0.142, +0.044] | 1.00 | 0.23 |
| 3y train / 3m hold | 50 | Drawdown | +0.13 pp | [-0.03 pp, +0.31 pp] | 1.00 | 0.32 |
| 3y train / 3m hold | 100 | Return | -1.04 pp | [-3.58 pp, +1.25 pp] | 1.00 | 0.20 |
| 3y train / 3m hold | 100 | Sharpe | -0.052 | [-0.171, +0.065] | 1.00 | 0.26 |
| 3y train / 3m hold | 100 | Drawdown | +0.08 pp | [-0.14 pp, +0.32 pp] | 1.00 | 0.29 |
| 5y train / 6m hold | 20 | Return | -1.03 pp | [-3.17 pp, +1.06 pp] | 1.00 | 0.18 |
| 5y train / 6m hold | 20 | Sharpe | -0.043 | [-0.165, +0.072] | 1.00 | 0.22 |
| 5y train / 6m hold | 20 | Drawdown | +0.67 pp | [+0.25 pp, +1.14 pp] | 0.070 | 0.23 |
| 5y train / 6m hold | 50 | Return | -0.92 pp | [-3.53 pp, +1.78 pp] | 1.00 | 0.28 |
| 5y train / 6m hold | 50 | Sharpe | -0.059 | [-0.205, +0.085] | 1.00 | 0.34 |
| 5y train / 6m hold | 50 | Drawdown | +0.41 pp | [-0.04 pp, +0.95 pp] | 1.00 | 0.33 |
| 5y train / 6m hold | 100 | Return | -0.67 pp | [-3.15 pp, +1.93 pp] | 1.00 | 0.33 |
| 5y train / 6m hold | 100 | Sharpe | -0.060 | [-0.195, +0.070] | 1.00 | 0.42 |
| 5y train / 6m hold | 100 | Drawdown | +0.38 pp | [-0.15 pp, +0.98 pp] | 1.00 | 0.31 |
| 5y train / 12m hold | 20 | Return | -1.58 pp | [-3.46 pp, -0.02 pp] | 1.00 | 0.27 |
| 5y train / 12m hold | 20 | Sharpe | -0.075 | [-0.197, +0.025] | 1.00 | 0.24 |
| 5y train / 12m hold | 20 | Drawdown | +0.75 pp | [+0.03 pp, +1.59 pp] | 1.00 | 0.22 |
| 5y train / 12m hold | 50 | Return | -1.90 pp | [-4.13 pp, +0.22 pp] | 1.00 | 0.39 |
| 5y train / 12m hold | 50 | Sharpe | -0.092 | [-0.219, +0.023] | 1.00 | 0.38 |
| 5y train / 12m hold | 50 | Drawdown | +0.44 pp | [-0.34 pp, +1.31 pp] | 1.00 | 0.38 |
| 5y train / 12m hold | 100 | Return | -1.52 pp | [-4.31 pp, +0.86 pp] | 1.00 | 0.31 |
| 5y train / 12m hold | 100 | Sharpe | -0.072 | [-0.199, +0.043] | 1.00 | 0.37 |
| 5y train / 12m hold | 100 | Drawdown | +0.35 pp | [-0.39 pp, +1.13 pp] | 1.00 | 0.42 |

Significant after Holm: no difference between the factor and sample estimators survives Holm adjustment. Episode correlations stay low across all designs (0.14–0.42). The low episode correlations show that the two estimators lead to genuinely different portfolios.

Read as exploratory: the factor estimator trades a little return (point estimates −0.7 to −1.9 pp, never significant) for slightly shallower drawdowns (+0.08 to +0.75 pp; three cells have intervals above zero, but none survives Holm). That fits a more stable, more MV-like portfolio, not a better higher-moment signal.

## Numerical protocol

The protocol is the same as v18, re-run for the new objective:
- **20-vs-40 gate:** the 40-start search found no material improvement (max gap 6.1 × 10<sup>-8</sup>, threshold 10<sup>-5</sup>). MV by SOLNP matched the exact QP to 3.3 × 10<sup>-7</sup>.
- **Pilot gate:** passed.
- **Full run:** 139,700 fits. Rescue was needed in 1396, the minimum post-rescue valid starts was 19 of 20, and the largest constraint error was 4.6 × 10<sup>-13</sup>.
- **Final audit verdict:** PASS.

The known-failure replay gate was dropped, because it replays a failure specific to the v18 sample estimator. Rescue stays enabled and the 18/20 rule is unchanged. See [`results/gates/`](results/gates/) and [`results/audit/FINAL_AUDIT.txt`](results/audit/FINAL_AUDIT.txt).

## Caveats

- **Naming:** model columns keep their v18 names (`MVSK_EMP_XI2` and so on) so that the report code runs unchanged. In v19 they use the factor estimator.
- **Data:** same free-data limits as v18 (survivorship, no delisting returns). Both estimators share them, so the factor-vs-sample comparison is unaffected.
- **One structure only:** this is one structured estimator. Others (multi-factor, PCA-based, or shrinkage towards a factor target) could behave differently.
- **Run history:** the run was interrupted several times (a killed process and Windows power events) and resumed from checkpoints. The engine checks every checkpoint against the code and input hashes. See `docs/PATCH_NOTES.md` for the resume-guard fix.

## Reference

The estimator follows the single-factor structured co-moment approach of Martellini, L. & Ziemann, V. (2010), "Improved Estimates of Higher-Order Comoments and Implications for Portfolio Selection", *Review of Financial Studies* 23(4), [doi:10.1093/rfs/hhp099](https://doi.org/10.1093/rfs/hhp099). The frozen spec marks this citation "to be verified"; it was checked against Crossref on 2026-12-16. The spec itself is left unedited.

## Reproduce

```powershell
$env:MVSK_PROJECT_DIR = "C:/path/to/v19_project"   # needs mvsk_v17_FINAL/free_inputs_exact, as for v18
Rscript v19_factor/RUN_ALL_v19.R
Rscript v19_factor/scripts/05_compare_v19_v18.R --v19=<v19 output> --v18=<v18 output> --out=<folder>
```
