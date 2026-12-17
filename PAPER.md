# Higher moments do not help: an out-of-sample test of MVSK against mean–variance on point-in-time S&P 500 universes

*Free-data study. Status: `FREE_DATA_APPROXIMATION_NOT_PAPER_GRADE`. All numbers below are read from the CSV files under `results/`.*

## Abstract

I test whether adding skewness and kurtosis to a long-only portfolio objective (MVSK) improves out-of-sample results over mean–variance (MV). The test uses 100 persistent random universes each of 20, 50 and 100 stocks, drawn from S&P 500 membership replayed at exact effective dates, under three estimation/holding designs from 2015 to 2026, net of 10 bp costs. Inference uses a paired hierarchical bootstrap (B = 5,000) with Holm adjustment. MVSK has a higher mean return than MV in 4 of 9 design × size cells and a higher Sharpe ratio in 1 of 9. No return or Sharpe difference survives multiplicity control. MVSK has deeper drawdowns in all 9 cells, significantly so for 20-stock portfolios at 3y/3m (−0.29 pp, global-Holm p = 0.011) and 5y/6m (−0.71 pp, p = 0.016). Placebos that shuffle the higher-moment information do no worse than the real signal. MVSK portfolios are more concentrated and trade more than MV portfolios, which is consistent with the drawdown result. Because the MVSK problem is non-convex, the run was gated by a predeclared numerical protocol, and the optimiser can be ruled out as the cause of the null result.

## 1. Question

Investors care about crash risk and lottery-like payoffs, which mean and variance do not capture. Adding skewness (preferred positive) and kurtosis (preferred low) to the objective is the textbook fix. But third and fourth moments are much harder to estimate than means and covariances. The question is practical: **after estimation error and costs, does MVSK do better than MV out of sample?**

**Why a careful null result is useful.** Several studies report gains from higher-moment portfolios. Many of those results are in-sample, use few assets, or rely on structured (factor-based) co-moment estimators rather than sample moments. Positive results are also published far more often than null ones, so the visible literature probably overstates the benefit. This study is meant as a counterweight:
- hypotheses, parameters and the risk-aversion setting were fixed before the run (locked internally; not filed in a public registry);
- 100 random universes, not one hand-picked set;
- multiple-testing control across all cells;
- an information placebo that shuffles the higher-moment estimates across stocks. As far as I know this check is uncommon in this literature, and it is what separates "MVSK uses real information" from "MVSK just builds a different portfolio".

*(Citations for the literature claims are being verified before they are added.)*

## 2. Design

**Universe.** S&P 500 membership is rebuilt from Wikipedia's change history and evaluated at each rebalance cutoff on its exact effective date. For each N ∈ {20, 50, 100}, 100 persistent random tracks are drawn, stratified by sector × ADV60 liquidity tercile. A track keeps every name while it stays eligible and replaces only names that drop out. Repeated universes widen cross-sectional coverage, but they do not create new market histories. The bootstrap resamples both dimensions for that reason.

**Models.** The primary comparison is MVSK with shrunk empirical moments (mean shrinkage 0.5, higher-moment shrinkage n₀ = 500, shrunk covariance, risk aversion 3, ξ = 2, kurtosis penalty 0.25) against MV. The secondary models are MVS (skew only), MVK (kurtosis only) and equal weight. All portfolios are long-only and fully invested, with a 15% cap per stock, 10 bp cost per dollar traded and a 10 bp turnover penalty in the objective. The full frozen specification is in `results/audit/model_freeze.R`.

**Designs.** 3-year estimation / 3-month hold (46 rebalances), 5y/6m (23) and 5y/12m (11).

**Metrics.** Per holding episode: annualised return, annualised Sharpe and −(max drawdown), all as MVSK − MV differences.

**Inference.** A paired hierarchical bootstrap over rebalance-time blocks and whole universe tracks, with B = 5,000. Holm adjustment is applied within each family and globally across the 27 primary tests. There are 19 information placebos (5y/6m, N = 50) that shuffle which asset gets which higher-moment estimate while keeping μ and Σ fixed.

**Pre-registration.** The hypotheses and model were locked on 2026-09-10/11, before the experiments in this repository were run. The test window (2015–2026) does not post-date the lock, so this is a historical robustness test, not prospective confirmation.

## 3. Results

**Primary comparison** (`results/report/tables/Table_2_primary_MVSK_vs_MV.csv`; figure `results/report/figures/01_primary_forest.png`).

| Design | N | Return (pp) | Sharpe | Drawdown (pp) | Drawdown p_global |
|---|---|---|---|---|---|
| 3y/3m | 20 | +0.43 | −0.050 | −0.29 | **0.011** |
| 3y/3m | 50 | −0.44 | −0.067 | −0.18 | 0.41 |
| 3y/3m | 100 | −0.89 | −0.076 | −0.14 | 1.00 |
| 5y/6m | 20 | +0.30 | −0.039 | −0.71 | **0.016** |
| 5y/6m | 50 | −0.33 | −0.075 | −0.49 | 1.00 |
| 5y/6m | 100 | −1.67 | −0.153 | −0.69 | 0.34 |
| 5y/12m | 20 | +0.92 | +0.000 | −0.76 | 0.80 |
| 5y/12m | 50 | +0.69 | −0.027 | −0.62 | 1.00 |
| 5y/12m | 100 | −0.06 | −0.077 | −0.85 | 0.73 |

- **Return:** positive in 4 of 9 cells (all three N = 20 cells and 5y/12m N = 50). Every global-Holm p-value is 1.00.
- **Sharpe:** positive in 1 of 9 (5y/12m N = 20, +0.0003). The largest deficit is 5y/6m N = 100 (−0.153, raw p = 0.03, global-Holm p = 0.73).
- **Drawdown:** worse for MVSK in all 9 cells. Two cells (N = 20 at 3y/3m and 5y/6m) stay significant after global adjustment.
- **Win rates:** per-episode win rates sit at or below 50% (Table 2, `beat_frequency`). The edge, where it exists, is not concentrated in a few episodes in MVSK's favour (`results/report_plus/tables/episode_edge_stability.csv`).

**Secondary models** (`Table_3_secondary_ablations.csv`). Kurtosis-only (MVK) portfolios have deeper drawdowns than MV in all 9 cells, each with a 95% interval below zero (unadjusted). Skewness-only (MVS) portfolios have shallower drawdowns in all 9 cells but lower return and Sharpe in all 9. The drawdown cost of MVSK therefore comes from the kurtosis term. Equal weight has a higher mean return than MV in all 9 cells, none significant.

**Placebos** (`Table_4_information_placebo.csv`, `results/report_plus/figures/08_placebo_advantage_distribution.png`). Real MVSK minus the mean placebo is negative for return (−0.88 pp), Sharpe (−0.065) and drawdown (−0.34 pp), and none is significant. The higher-moment information carries no detectable signal beyond what an arbitrary reassignment produces.

**Allocation behaviour** (`Table_6`, `Table_7`). MVSK portfolios are more concentrated than MV portfolios. At N = 20 they have about 7.1–7.2 effective holdings against 7.8–8.1 for MV, and about 5 names at the 15% cap against about 3.5. At N = 100 the gap is wider: about 7.6 against 8.9–9.5. MVSK also trades more (5y/6m, N = 20: 0.44 against 0.39 of the portfolio per rebalance). More concentration with no return premium fits the deeper drawdowns.

**Why the signal is weak.** The fourth-moment estimates rest on few effective observations. A handful of extreme days carry most of the kurtosis mass (`results/report/figures/08_effective_fourth_moment_N.png`, `09_top5_fourth_moment_concentration.png`). Even heavy shrinkage leaves those estimates noisy, and the optimiser turns the noise into concentrated bets. The mechanism regressions (`Table_5`) find no dispersion variable that reliably predicts when MVSK wins. They are exploratory associations, not causal evidence.

## 4. Numerical protocol

MVSK with up to 100 assets is a non-convex problem, solved here with SOLNP. If the optimiser misses better optima, the comparison measures the solver and not the model. The protocol was built up as weaknesses were found (`docs/PROTOCOL_HISTORY.md`):

1. **Start points.** The earlier 8-start search used mostly boundary-heavy random starts, which often failed to converge, and an interior-start audit showed this could change the selected optimum. All starts are now strictly interior and deterministic.
2. **How many starts.** An adaptive rule chose K = 12 on a calibration set and then failed an independent holdout: K = 20 found a utility gain of 5.4 × 10⁻⁵. K was therefore fixed at 20, not tuned, and tested against a doubled reference.
3. **20-vs-40 saturation gate.** On 27 fresh episodes not used by either earlier gate, the 20 production starts are an exact prefix of a 40-start reference. The 40-start search never beat the 20-start search by more than the 10⁻⁵ materiality threshold (largest gap 1.2 × 10⁻⁷). The best basin was found within the first 4 starts in every episode, and the median is 18 of 20 starts rediscovering it. MV solved by SOLNP matched the exact convex QP to 3.3 × 10⁻⁷.
4. **Validity rule.** Only finite, feasible, converged solutions may compete, and at least 18 of 20 starts must be valid for every fit. A non-converged solution is never used as a fallback.
5. **The stop, and the fix.** The first full run passed every gate and then stopped itself at a fit with 17/20 valid starts (3y/3m, period 1, N = 100). Relaxing the rule to 17/20 after seeing the failure would have weakened a predeclared standard. Instead, a failed start family is re-polished deterministically, in a fixed order:
   - the returned iterate, projected onto the constraints, mixed 85/15 with equal weight;
   - the original start mixed 90/10 with equal weight;
   - the original start mixed 75/25 with equal weight;
   - the original start mixed 50/50 with equal weight.

   The objective, constraints and tolerance are unchanged. Before the new full run was allowed, a **known-failure replay gate** had to reproduce the 17/20 case (found at universe 50), rescue it to 20/20, and show that 40 starts did no better (gap 8.2 × 10⁻⁹).
6. **Outcome.** The full run made 139,700 fits. Rescue was used in 83 of them (0.06%, 130 start families). Every fit finished with 20/20 valid starts and 0 fallbacks, and the largest constraint error was 5.8 × 10⁻¹³ (`results/audit/FINAL_SOLVER_QUALITY.csv`). Correcting the solver between versions changed the sign of 2–7% of episode outcomes (`results/report_plus/tables/v17_v18_correction_impact_summary.csv`). That is why the gates were worth the effort.

Passing these gates supports the claim that the 20-start search is saturated under the tested conditions. It does not prove global optimality.

## 5. Limitations

- **Data.** Membership comes from Wikipedia and prices from Yahoo Finance. The data has no delisting returns, tickers are not permanent identifiers, sector history is incomplete, ADV60 stands in for size, and some dead tickers are missing, so survivorship bias remains. These biases apply to both strategies, which makes a reversal of the comparison unlikely, but the absolute performance numbers should not be quoted as CRSP-grade.
- **Independence.** 100 universes do not make 100 independent histories. The effective sample is 46, 23 or 11 rebalance periods.
- **Timing.** This is not a post-lock prospective test.
- **Scope.** One MVSK specification (ξ = 2 with fixed shrinkage) is tested, by design. Other utility weights were not searched, because searching them would bring back the selection bias the lock exists to prevent.

## 6. Reproducibility

The pipeline runs with one command (`RUN_ALL.R`): self-test, solver gate, known-failure replay, pilot, full run, reports and audit. Code and input hashes are frozen in `results/audit/file_hashes.csv`. A clean, unattended rerun from this code (2026-11-29 to 2026-12-03) reproduced every result table, p-value and audit figure byte for byte. Only files that record timestamps or folder paths differ. Price data is not redistributed (`data/README.md`).

## Future work

A CRSP version (PERMNO identifiers, delisting returns, official S&P 500 history) through a university WRDS licence would turn this into a paper-grade test. The engine's input layer is the only part that would change.
