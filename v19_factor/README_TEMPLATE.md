# v19 follow-up: MVSK with a structured (single-factor) higher-moment estimator

*Results generated {{GENERATED}} by `scripts/fill_v19_results.R`. Run status: `{{RUN_STATUS}}`.*

## Why this follow-up

v18 found no out-of-sample gain from MVSK when skewness and kurtosis come from (shrunk) sample moments. A common reply is that sample co-moments are too noisy and that the published MVSK gains use *structured* estimators. v19 tests that directly. It changes one thing, the higher-moment estimator, which becomes a single-factor model. Everything else is held fixed: data, universes, designs, objective, constraints, costs, inference and solver protocol. The specification was frozen on 2026-12-05, before any v19 output existed: [`FROZEN_SPEC_v19.md`](FROZEN_SPEC_v19.md).

**Estimator.** Each stock is regressed on an equal-weighted point-in-time market factor over the training window: r_it = a_i + β_i f_t + e_it. Portfolio skewness and kurtosis then follow from β, the factor's own moments and the residual moments. Residuals are assumed independent, which removes almost all of the N³ and N⁴ co-moment parameters that make sample estimates noisy.

## Answer

[WRITE: one or two sentences. State the answer to "does a structured estimator rescue MVSK?" with the headline numbers below.]

## Primary result: MVSK (factor) − MV

MVSK − MV per holding episode, averaged over 100 universes. Return and Sharpe are annualised within each episode. Drawdown = −(max drawdown), so a negative value means MVSK fell further. p_global is Holm-adjusted across all 27 primary tests. The last column repeats the v18 (sample-moment) drawdown difference for comparison.

{{MAIN_TABLE}}

MVSK had a higher mean return in **{{RETURN_WINS}} of {{N_CELLS}}** cells, a higher Sharpe ratio in **{{SHARPE_WINS}} of {{N_CELLS}}**, and a deeper drawdown in **{{DD_WORSE}} of {{N_CELLS}}**. Significant after global Holm adjustment: {{SIG_LIST}}.

Source: [`results/report/tables/Table_2_primary_MVSK_vs_MV.csv`](results/report/tables/Table_2_primary_MVSK_vs_MV.csv).

## Information placebo (5y/6m, N = 50)

The asset labels of the factor-model parameters (β, residual variance, skewness and kurtosis) are shuffled 19 times, keeping μ, Σ and the factor's moments fixed. If the real estimates carry information, real MVSK should beat the placebos.

{{PLACEBO_TABLE}}

[WRITE: one sentence. Does the real factor signal beat the shuffled one?]

## Secondary (exploratory): factor estimator vs sample estimator

This is the direct question: on the **same** episodes, does MVSK with factor moments do better than MVSK with sample moments (v18)? The two runs pair episode by episode, because universe seeds do not depend on the output folder. Pairing check on {{PAIRED_EPISODES}} episodes: {{PAIRING_PASS}}. The episode keys match exactly, and equal weight, which ignores higher moments, gives identical results in both runs. Inference reuses the v19 bootstrap draws. Holm is applied across these 27 tests, separately from the primary family.

{{SECONDARY_TABLE}}

Significant after Holm: {{SECONDARY_SIG}}. [CHECK: episode correlations were 0.14–0.32 on 3y/3m. If they stay low, keep this:] The low episode correlations show that the two estimators lead to genuinely different portfolios.

[WRITE: one or two sentences of interpretation, kept exploratory.]

## Numerical protocol

The protocol is the same as v18, re-run for the new objective:
- **20-vs-40 gate:** the 40-start search found no material improvement (max gap {{GATE_GAP}}, threshold 10<sup>-5</sup>). MV by SOLNP matched the exact QP to {{QP_GAP}}.
- **Pilot gate:** passed.
- **Full run:** {{TOTAL_FITS}} fits. Rescue was needed in {{RESCUED_FITS}}, the minimum post-rescue valid starts was {{MIN_VALID}} of 20, and the largest constraint error was {{MAX_SUM_ERR}}.
- **Final audit verdict:** {{AUDIT_VERDICT}}.

The known-failure replay gate was dropped, because it replays a failure specific to the v18 sample estimator. Rescue stays enabled and the 18/20 rule is unchanged. See [`results/gates/`](results/gates/) and [`results/audit/FINAL_AUDIT.txt`](results/audit/FINAL_AUDIT.txt).

## Caveats

- **Naming:** model columns keep their v18 names (`MVSK_EMP_XI2` and so on) so that the report code runs unchanged. In v19 they use the factor estimator.
- **Data:** same free-data limits as v18 (survivorship, no delisting returns). Both estimators share them, so the factor-vs-sample comparison is unaffected.
- **One structure only:** this is one structured estimator. Others (multi-factor, PCA-based, or shrinkage towards a factor target) could behave differently.
- **Run history:** the run was interrupted several times (a killed process and Windows power events) and resumed from checkpoints. The engine checks every checkpoint against the code and input hashes. See `docs/PATCH_NOTES.md` for the resume-guard fix.

## Reproduce

```powershell
$env:MVSK_PROJECT_DIR = "C:/path/to/v19_project"   # needs mvsk_v17_FINAL/free_inputs_exact, as for v18
Rscript v19_factor/RUN_ALL_v19.R
Rscript v19_factor/scripts/05_compare_v19_v18.R --v19=<v19 output> --v18=<v18 output> --out=<folder>
```
