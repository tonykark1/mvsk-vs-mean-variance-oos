# Do skewness and kurtosis help? MVSK vs mean–variance, out of sample

[![tests](https://github.com/tonykark1/mvsk-vs-mean-variance-oos/actions/workflows/tests.yaml/badge.svg)](https://github.com/tonykark1/mvsk-vs-mean-variance-oos/actions/workflows/tests.yaml)
[![coverage](https://img.shields.io/endpoint?url=https://raw.githubusercontent.com/tonykark1/mvsk-vs-mean-variance-oos/main/tests/coverage-badge.json)](tests/run_tests.R)
[![licence: MIT](https://img.shields.io/badge/licence-MIT-blue.svg)](LICENSE)
[![release](https://img.shields.io/github/v/release/tonykark1/mvsk-vs-mean-variance-oos)](https://github.com/tonykark1/mvsk-vs-mean-variance-oos/releases)
[![R 4.6](https://img.shields.io/badge/R-4.6-276DC3.svg)](results/audit/sessionInfo.txt)

**[Quick start](#quick-start) · [Main result](#main-result) · [Which moment?](#which-moment-does-the-damage) · [v19 follow-up](v19_factor/README.md) · [Validation findings](#validation-findings) · [Reproduce](#reproduce) · [Write-up](PAPER.md) · [Cite](#cite)**

| Model card | |
|---|---|
| **Question** | Does adding skewness and kurtosis to a mean–variance objective improve out-of-sample portfolios? |
| **Models** | MVSK (shrunk sample moments, ξ = 2) vs mean–variance. Secondary: MVS, MVK, equal weight |
| **Data** | S&P 500 point-in-time membership (Wikipedia change log) and Yahoo adjusted prices, 2015-01 to 2026-09. Free data, not CRSP |
| **Evaluation** | 100 random universes × N ∈ {20, 50, 100} × 3 train/hold designs. Paired hierarchical bootstrap (B = 5,000), Holm correction over 27 primary tests, 19 information placebos |
| **Headline** | No out-of-sample gain. MVSK has deeper drawdowns in 9 of 9 cells, significant for N = 20 in two designs. A v19 rerun with structured (single-factor) higher moments does not change this: [v19](v19_factor/README.md) |
| **Validated by** | Solver gates (20 vs 40 starts, known-failure replay, pilot), a rerun with byte-identical report tables, and an external cross-check against quadprog and SciPy |
| **Intended use** | Research evidence and a reusable test harness for higher-moment portfolio objectives. Not a production allocation model |
| **Limits** | Survivorship bias, no delisting returns, test window not after the hypothesis lock. See [findings](#validation-findings) |

**Short answer: no.** Adding skewness and kurtosis to the portfolio objective (mean–variance–skewness–kurtosis, MVSK) did not beat plain mean–variance (MV) out of sample on S&P 500 stocks. Across 9 cells (3 train/hold designs × 3 portfolio sizes), MVSK had a higher mean return in **4 of 9** and a higher Sharpe ratio in **1 of 9**, and none of those differences survives multiplicity control. MVSK had **deeper drawdowns in all 9 cells**. That difference is significant after global Holm adjustment for the 20-stock portfolios in two designs: 3y/3m (p = 0.011) and 5y/6m (p = 0.016). The real higher-moment signal does no better than 19 information placebos, which shuffle which stock gets which higher-moment estimate.

The experiment is built to make that negative result believable: 100 persistent random universes drawn from point-in-time S&P 500 membership, 3 horizons, a 5,000-draw hierarchical bootstrap, multiplicity-adjusted p-values, and a **numerical protocol that stops the run rather than let a weak optimiser through**. That protocol has a predeclared 18-of-20 converged-start rule and a 20-vs-40-start saturation gate. When the full run hit a fit with only 17 of 20 valid starts, the rule was not relaxed. A deterministic rescue was added and proven on the exact failing case before the run restarted.

![Primary MVSK − MV estimates with bootstrap intervals](results/report/figures/01_primary_forest.png)

## Research history

1. **[v17 solver audit](https://github.com/tonykark1/mvsk/tree/bd0646fdc7938c342f4a460fb29e1eddde55a9b0)** identified a numerical failure. Only one of eight starts converged in each of the [20 audited episodes](validation_reference/v17_quick_validation_episodes.csv). The audit explains the redesign. Its strategy returns are excluded from the comparison.
2. **[v18 main experiment](#main-result)** uses deterministic interior starts. The [failure replay](results/gates/known_failure_replay/KNOWN_FAILURE_REPLAY_STATUS.txt) tests the recovery procedure against the original acceptance threshold.
3. **[v19 sensitivity study](v19_factor/README.md)** changes the higher-moment estimator. Each version retains its own frozen implementation and replay instructions.

## Quick start

From the repository root, run the engine tests and a simulated portfolio fit with 20 starts. These checks require Rsolnp, corpcor, digest, ggplot2, scales and testthat. The [full study](#reproduce) also requires external price data and checkpoints.

```sh
Rscript tests/run_tests.R
Rscript examples/quick_start.R
```

The [quick start](examples/quick_start.R) and [external solver check](examples/cross_check.R) use the same [seeded returns and moments](examples/skewed_fixture.R). The optimisers run separately. To repeat the solver comparison, run the following in a scratch copy with quadprog, NumPy and SciPy installed. This refreshes the comparison files, including run times.

```sh
Rscript examples/cross_check.R
python examples/cross_check_scipy.py
```

Output (R 4.6.1, Rsolnp 2.0.1):

```
     ann_mean ann_vol  skew  ex_kurt max_weight holdings valid_starts
MVSK   0.0943  0.0716 0.214 1.54e-07       0.15       10           20
MV     0.0998  0.0715 0.129 2.37e-01       0.15       12           20
     best_start
MVSK         17
MV           10
```

In sample, MVSK gives up a little mean (9.4% vs 10.0%) to buy more skewness and near-zero excess kurtosis at the same volatility. The study asks whether that trade still pays out of sample. It does not. Tests: `Rscript tests/run_tests.R` (add `--coverage` for line coverage).

## External cross-check

The engine's solutions were re-derived on the quick-start data with independent tools ([`examples/cross_check.R`](examples/cross_check.R), then [`examples/cross_check_scipy.py`](examples/cross_check_scipy.py)):

| Check | Engine | External | Utility gap (external − engine) | Max weight difference |
|---|---|---|---|---|
| MV portfolio | SOLNP, 20 starts | `quadprog` exact convex QP | 7.4 × 10⁻⁹ | 1.6 × 10⁻⁷ |
| MVSK portfolio | SOLNP, 20 starts | SciPy SLSQP, 200 random starts, objective re-implemented in NumPy from its formula | 1.8 × 10⁻⁷ | 5.2 × 10⁻⁴ |
| MVSK objective value | R engine | NumPy re-implementation, at the engine's weights | 1.4 × 10⁻¹⁷ | — |

Both external optimisers land within the study's 10⁻⁵ materiality threshold of the engine's answer. The MVSK weights differ slightly more than the utility because the optimum is flat. Results: [`results/cross_check/`](results/cross_check/).

### Timing

One fit with K = 20 starts on a single core, using the quick-start data generator with T = 750 days. Measured while the v19 run occupied the other cores, so these are upper bounds:

| N | MV fit | MVSK fit | Valid starts |
|---|---|---|---|
| 20 | 1.8 s | 2.0 s | 20 / 20 |
| 50 | 4.6 s | 8.5 s | 20 / 20 |
| 100 | 13.0 s | 22.4 s | 20 / 20 |

The full study is 139,700 fits plus the bootstrap and placebos, which took about 2–3 days on 8 workers.

## Main result

The table shows MVSK − MV per holding episode, averaged over 100 universes. Return and Sharpe are annualised within each episode. Drawdown = −(max drawdown), so a negative value means MVSK fell further. p_global is the Holm-adjusted p-value across all 27 primary tests.

| Design | N | Return | p_global | Sharpe | p_global | Drawdown | p_global |
|---|---|---|---|---|---|---|---|
| 3y train / 3m hold | 20 | +0.43 pp | 1.00 | −0.050 | 1.00 | **−0.29 pp** | **0.011** |
| 3y train / 3m hold | 50 | −0.44 pp | 1.00 | −0.067 | 1.00 | −0.18 pp | 0.41 |
| 3y train / 3m hold | 100 | −0.89 pp | 1.00 | −0.076 | 1.00 | −0.14 pp | 1.00 |
| 5y train / 6m hold | 20 | +0.30 pp | 1.00 | −0.039 | 1.00 | **−0.71 pp** | **0.016** |
| 5y train / 6m hold | 50 | −0.33 pp | 1.00 | −0.075 | 1.00 | −0.49 pp | 1.00 |
| 5y train / 6m hold | 100 | −1.67 pp | 1.00 | −0.153 | 0.73 | −0.69 pp | 0.34 |
| 5y train / 12m hold | 20 | +0.92 pp | 1.00 | +0.000 | 1.00 | −0.76 pp | 0.80 |
| 5y train / 12m hold | 50 | +0.69 pp | 1.00 | −0.027 | 1.00 | −0.62 pp | 1.00 |
| 5y train / 12m hold | 100 | −0.06 pp | 1.00 | −0.077 | 1.00 | −0.85 pp | 0.73 |

Source: [`results/report/tables/Table_2_primary_MVSK_vs_MV.csv`](results/report/tables/Table_2_primary_MVSK_vs_MV.csv), which also has the 95% bootstrap intervals, raw p-values, within-family Holm p-values and episode win rates. The write-up is in [`PAPER.md`](PAPER.md).

## Which moment does the damage?

The secondary models switch on one higher moment at a time against the same MV baseline. Counts are out of the 9 cells. "Interval below/above 0" means the 95% bootstrap interval excludes zero (unadjusted):

| Model vs MV | Higher return | Higher Sharpe | Shallower drawdown | Drawdown interval below 0 | Drawdown interval above 0 |
|---|---|---|---|---|---|
| MVS (skewness only) | 0 / 9 | 0 / 9 | **9 / 9** | 0 | 2 |
| MVK (kurtosis only) | 7 / 9 | 1 / 9 | 0 / 9 | **9** | 0 |
| MVSK (both) | 4 / 9 | 1 / 9 | 0 / 9 | 7 | 0 |
| Equal weight (1/N) | 9 / 9 | 8 / 9 | 1 / 9 | 2 | 0 |

The drawdown damage comes from the **kurtosis** term. Kurtosis-only portfolios fall further than MV in every cell. Skewness alone slightly cushions drawdowns but gives up return. This fits the mechanism in [`PAPER.md`](PAPER.md): fourth-moment estimates rest on a few extreme days, so the optimiser turns noise into concentrated bets. Equal weight also has a higher mean return than MV in all 9 cells, though none of those differences is significant, which echoes the familiar finding that 1/N is hard to beat out of sample. Source: [`Table_3_secondary_ablations.csv`](results/report/tables/Table_3_secondary_ablations.csv) and Table 2.

## Why this result is worth having

Several studies report MVSK gains. Many are in-sample, use few assets, or use structured co-moment estimators. Positive results also get published far more often than null ones. This is a counterweight: a null result with the hypotheses fixed before the run, 100 random universes, multiple-testing control, and an information placebo (shuffled higher-moment estimates). As far as I know that placebo is rarely run, and it is what tests whether MVSK uses real information at all.

## Follow-up: does a structured estimator rescue MVSK? (v19)

**No.** v19 reran the full study with one change: skewness and kurtosis come from a single-factor model instead of sample moments. The specification was frozen before the run. With factor moments, MVSK had a higher mean return than MV in 0 of 9 cells, a higher Sharpe ratio in 0 of 9, and a deeper drawdown in 9 of 9. None of the 27 primary tests is significant after global Holm adjustment. Compared with sample-moment MVSK on the same 24,000 episodes (exploratory), no difference survives Holm adjustment either: the factor estimator gives slightly shallower drawdowns but slightly lower returns. Full write-up: [`v19_factor/README.md`](v19_factor/README.md).

## Where this started: the claim being tested

In March 2025 I posted a backtest in which MVSK clearly beat MV. This repository rebuilds that test so it can no longer fool me:

| | 2025 backtest | This study |
|---|---|---|
| Stocks | 30 names chosen in 2024, including NVDA and TSLA, which drove most of the return | 100 random universes from point-in-time S&P 500 membership, N = 20, 50, 100 |
| Risk-aversion setting | the best of 1,000 values, chosen after seeing the results | ξ = 2, fixed before the run (choosing it afterwards is textbook backtest overfitting) |
| Out-of-sample evidence | one 5-year path, about 60 monthly returns | 3 designs, 24,000 holding episodes per model |
| Inference | one CAPM regression, with 1,000 near-identical portfolios treated as independent data | paired hierarchical bootstrap, Holm correction, 19 placebos |
| Costs | none | 10 bp per dollar traded |
| Result | "MVSK beats MV" | no gain, and deeper drawdowns in 9 of 9 cells |

## What was tested

| | |
|---|---|
| Models | MVSK with shrunk empirical moments (ξ = 2) vs MV. Secondary: MVS, MVK, equal weight |
| Constraints | long-only, fully invested, 15% cap per stock, 10 bp cost per dollar traded |
| Universe | 100 persistent random tracks for each N ∈ {20, 50, 100}, from S&P 500 membership replayed at exact effective dates. Tracks are stratified by sector × liquidity tercile, and a name is replaced only when it becomes ineligible |
| Designs | 3y/3m (46 rebalances), 5y/6m (23), 5y/12m (11), 2015-01 to 2026-09 |
| Inference | paired hierarchical bootstrap (time blocks × whole tracks), B = 5,000, Holm within family and globally |
| Placebos | 19 shuffles of higher-moment identities that keep μ and Σ (5y/6m, N = 50) |
| Optimiser | SOLNP, 20 deterministic interior start families, at least 18/20 valid, deterministic rescue. 139,700 fits, 0 fallbacks |

## Numerical protocol (why the null result can be trusted)

MVSK is non-convex. A weak optimiser could make MVSK look worse, or better, than it really is. So the run has to pass these gates before it is allowed to start:

1. **20-vs-40 saturation gate.** On 27 fresh episodes, the 20-start production search was compared with a 40-start reference whose first 20 starts are the same. The 40-start search never found a materially better optimum: max gap 1.2 × 10⁻⁷ against a 10⁻⁵ threshold. MV-by-SOLNP also matched an exact convex QP to 3.3 × 10⁻⁷. → [`results/gates/solver_gate_20v40/`](results/gates/solver_gate_20v40/SOLVER_GATE_STATUS.txt)
2. **Known-failure replay.** The first full run stopped itself on one fit with 17/20 valid starts. Instead of lowering the predeclared 18/20 rule, failed start families are now re-polished from fixed interior points, with the same objective and tolerances. The gate must reproduce the 17/20 failure, repair it (to 20/20) and confirm that 40 starts do no better (gap 8.2 × 10⁻⁹). → [`results/gates/known_failure_replay/`](results/gates/known_failure_replay/KNOWN_FAILURE_REPLAY_STATUS.txt)
3. **End-to-end pilot** (U = 2, B = 199) before the full U = 100, B = 5,000 run. → [`results/gates/pilot_gate/`](results/gates/pilot_gate/PILOT_GATE_STATUS.txt)

In the full run, the rescue was needed in 83 of 139,700 fits (0.06%). After rescue every fit had 20/20 valid starts, and the largest feasibility error was 5.8 × 10⁻¹³. → [`results/audit/FINAL_AUDIT.txt`](results/audit/FINAL_AUDIT.txt). The history of how the protocol got here is in [`docs/PROTOCOL_HISTORY.md`](docs/PROTOCOL_HISTORY.md).

## Validation findings

Scope: a research test of whether higher-moment portfolio objectives add value out of sample on large-cap US equities. It is not a production allocation model. For the data limits, see [Data and limitations](#data-and-limitations).

| ID | Area | Finding | Severity | Status | Evidence |
|---|---|---|---|---|---|
| F1 | Optimiser (v17) | Random starts were sparse and on the boundary. In every audited episode only 1 of 8 starts converged, and better optima existed in 4 of 20 episodes (up to 13% of utility) | High | Fixed in v18: 20 strictly interior deterministic starts, 18/20 rule | [`v17_quick_validation_SUMMARY.txt`](validation_reference/v17_quick_validation_SUMMARY.txt) |
| F2 | Optimiser | A non-convex problem has no guarantee of a global optimum | Medium | Mitigated: the 20-vs-40-start saturation gate on 27 fresh episodes found a max gap of 1.2 × 10⁻⁷ against a 10⁻⁵ threshold. SciPy SLSQP from 200 starts finds no material improvement either | [`solver_gate_20v40/`](results/gates/solver_gate_20v40/SOLVER_GATE_STATUS.txt), [cross-check](#external-cross-check) |
| F3 | Optimiser | The first full v18 run stopped on one fit with 17 of 20 valid starts | Medium | Fixed without relaxing the rule: deterministic rescue, then replay of the exact failure, which reached 20/20 and was confirmed against K = 40 | [`known_failure_replay/`](results/gates/known_failure_replay/KNOWN_FAILURE_REPLAY_STATUS.txt) |
| F4 | Benchmark | MV solved by SOLNP could differ from the true MV optimum | Low | Fixed: checked against an exact convex QP, max gap 3.3 × 10⁻⁷, and again with `quadprog` in the cross-check (7.4 × 10⁻⁹) | [`solver_gate_20v40/`](results/gates/solver_gate_20v40/SOLVER_GATE_STATUS.txt), [cross-check](#external-cross-check) |
| F5 | Reporting | The report stage crashed after the optimiser had finished | Low | Fixed: patched `03_report_plus.R`. Optimiser outputs unaffected | [`PATCH_NOTES.md`](docs/PATCH_NOTES.md) |
| F6 | Pipeline | `RUN_ALL.R` would not resume after a crash, because `FAILED/INCOMPLETE` matched `COMPLETE` | Low | Fixed (2026-12-15) | [`PATCH_NOTES.md`](docs/PATCH_NOTES.md) |
| F7 | Reproducibility | Could the published numbers be produced again? | — | Verified: a clean rerun matched 24,194 of 24,272 files byte for byte, including every table | [Reproduce](#reproduce) |
| F8 | Data | Free data: survivorship bias, no delisting returns, and tickers used as identifiers | Medium | Open, accepted. It affects MVSK and MV alike. A CRSP rerun is future work | [`data/README.md`](data/README.md) |
| F9 | Design | The test window does not post-date the hypothesis lock | Medium | Open, accepted: a historical robustness test, not prospective confirmation | [Data and limitations](#data-and-limitations) |
| F10 | Tests | Unit tests cover only part of the engine (line coverage in the badge). The full pipeline is checked by the gates and the audit instead | Low | Open, accepted | [`tests/`](tests/run_tests.R), [`FINAL_AUDIT.txt`](results/audit/FINAL_AUDIT.txt) |
| F11 | Estimator | Sample higher moments might be too noisy, and a structured estimator might rescue MVSK | Medium | Tested in v19 under a frozen spec: with single-factor moments MVSK still trails MV in all 9 cells on return and Sharpe, and no primary or factor-vs-sample test survives Holm | [`v19_factor/README.md`](v19_factor/README.md) |

## Repository layout

```
RUN_ALL.R, RUN_ALL.bat     one-command pipeline: self-test → gates → pilot → full run → reports → audit
scripts/                   experiment engine (mvsk_full_universe_experiment_v18_STRICT_SOLVER.R) and gate/report/audit stages
docs/                      frozen protocol, gate rationale, patch notes, output catalogue, protocol history, social preview card
examples/                  quick_start.R (one MVSK and one MV fit, seconds), cross_check.R + cross_check_scipy.py (quadprog / SciPy)
tests/                     testthat tests of the engine, run_tests.R --coverage writes the coverage badge
validation_reference/      episodes used by earlier solver gates (kept out of the fresh 20-vs-40 gate)
data/                      membership files, provenance, input hashes (no price data, see data/README.md)
results/report/            Tables 1–9, figures, non-technical summary
results/report_plus/       solver, rescue, stability and placebo diagnostics (tables under 1 MB)
results/audit/             final audit, frozen model spec, code and input hashes, sessionInfo
results/gates/             gate evidence and the original run logs
v19_factor/                structured-estimator follow-up (frozen spec, code, results)
```

## Reproduce

Requirements: R 4.6 with `Rsolnp`, `corpcor`, `quadprog`, `digest`, `ggplot2`, `scales`, `zoo`, `future`, `future.apply` (and optionally `gganimate` and `gifski`). The versions used are in [`results/audit/sessionInfo.txt`](results/audit/sessionInfo.txt).

The price inputs are not in this repository (see [`data/README.md`](data/README.md)). With the frozen inputs in place:

```powershell
$env:MVSK_PROJECT_DIR = "C:/path/to/project"   # must contain mvsk_v17_FINAL/free_inputs_exact (+ v17 checkpoints for the gates)
Rscript RUN_ALL.R
```

All outputs are written under `MVSK_PROJECT_DIR`. The full run takes about 2–3 days on 8 workers. The gates and pilot take about 1 hour.

- **Integrity:** the engine's SHA-256 (`9db6de0e…`) and the input hashes are recorded in [`results/audit/file_hashes.csv`](results/audit/file_hashes.csv) and [`data/INPUT_HASHES.csv`](data/INPUT_HASHES.csv). `RUN_ALL.R` refuses to mix checkpoints from a different code or protocol version.
- **Seeds:** bootstrap seeds include the output folder name, so keep the full run's folder named `mvsk_v18_FINAL_RESCUE` to reproduce the p-values exactly.
- **Reproduction check:** a clean, unattended rerun of `RUN_ALL.R` into a new folder (2026-11-29 to 2026-12-03) reproduced the published run. 24,194 of 24,272 files are byte-identical, including every report table (Tables 1–9), `all_designs_multiplicity.csv`, the final audit and all 174 result CSVs. The 78 that differ hold run timestamps or folder paths: progress logs, status files, checkpoint state, `model_freeze.R`, `sessionInfo.txt`, file manifests, and figure files that embed creation dates. All gates passed again, and the known-failure replay outputs are identical.
- **Where each result comes from:**

  | Output | Produced by | Location |
  |---|---|---|
  | Tables 1–9, figures 01–14, non-technical summary | engine report stage (`scripts/mvsk_full_universe_experiment_v18_STRICT_SOLVER.R`) | [`results/report/`](results/report/) |
  | Solver, rescue, stability and placebo diagnostics | `scripts/03_report_plus.R` | [`results/report_plus/`](results/report_plus/) |
  | 20-vs-40 gate, MV-vs-QP check | `scripts/01_solver_gate.R` | [`results/gates/solver_gate_20v40/`](results/gates/solver_gate_20v40/) |
  | Known-failure replay, pilot | `scripts/02_known_failure_replay_gate.R`, `scripts/02_pilot_gate.R` | [`results/gates/`](results/gates/) |
  | Final audit, hashes, sessionInfo | `scripts/04_final_audit.R` | [`results/audit/`](results/audit/) |
  | External cross-check | `examples/cross_check.R`, `examples/cross_check_scipy.py` | [`results/cross_check/`](results/cross_check/) |
  | v19 results and factor-vs-sample comparison | `v19_factor/RUN_ALL_v19.R`, `v19_factor/scripts/05_compare_v19_v18.R` | [`v19_factor/results/`](v19_factor/results/) |

  The full file-by-file list is in [`docs/OUTPUT_CATALOG.md`](docs/OUTPUT_CATALOG.md).
- **Report patch:** `scripts/03_report_plus.R` differs from the hash in `PACKAGE_MANIFEST.csv`. The original report stage crashed after the optimiser finished, and this patched version produced the published `REPORT_PLUS`. The optimiser outputs are unaffected (see `docs/PATCH_NOTES.md`).

## Data and limitations

This is a **free-data approximation, not a CRSP-grade study** (status label `FREE_DATA_APPROXIMATION_NOT_PAPER_GRADE`). Membership comes from Wikipedia's S&P 500 change history replayed at exact effective dates. Prices come from Yahoo Finance adjusted closes. The data has no delisting returns, tickers stand in for permanent identifiers, ADV is used as a size proxy, and Yahoo is missing some dead tickers, so survivorship bias remains. Those biases affect MVSK and MV alike, so they are unlikely to reverse a comparison between the two. A CRSP version would firm up the result, but it is listed as future work.

The hypotheses were locked on 2026-09-10/11, but the test window does not post-date the lock. This is therefore a historical robustness test, not prospective confirmation. The mechanism regressions are exploratory.

## Cite

GitHub's "Cite this repository" button uses [`CITATION.cff`](CITATION.cff). In BibTeX:

```bibtex
@software{karkantzelis_mvsk_2026,
  author  = {Karkantzelis, Antonios},
  title   = {Do skewness and kurtosis help? {MVSK} vs mean-variance, out of sample},
  year    = {2026},
  version = {0.2.0},
  url     = {https://github.com/tonykark1/mvsk-vs-mean-variance-oos}
}
```

## Licence

Code: MIT (see `LICENSE`). Third-party data stays under its provider's terms: the Wikipedia-derived membership files are CC BY-SA 4.0, and Yahoo Finance data is not redistributed.
