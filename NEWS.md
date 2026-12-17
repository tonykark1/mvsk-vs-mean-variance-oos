# News

## v0.2.0 (2026-12-16)

Adds the v19 follow-up: does a structured higher-moment estimator rescue MVSK?

- `v19_factor/`: frozen spec, code and results for a full rerun with one change. Skewness and kurtosis come from a single-factor model instead of sample moments. The result is still null: MVSK trails MV on return and Sharpe in all 9 cells, and none of the 27 primary tests survives Holm.
- Exploratory paired comparison against v18 on the same 24,000 episodes (`05_compare_v19_v18.R`). No factor-vs-sample difference survives Holm.
- Added `.gitattributes` (LF line endings) so the engine's sha256 stays stable on Windows checkouts.

## v0.1.0 (2026-12-15)

The first public release of the v18 study.

- Full frozen experiment: 100 universes, 3 designs, N = 20/50/100, B = 5,000, 19 information placebos. The result is null: MVSK does not beat mean–variance out of sample, and it has deeper drawdowns in all 9 cells.
- Numerical protocol: K = 20 strictly interior starts, at least 18/20 valid, deterministic rescue, a 20-vs-40 saturation gate, a known-failure replay gate and an end-to-end pilot gate.
- Reproduction: a clean unattended rerun matched 24,194 of 24,272 output files byte for byte, including every report table.
- Added `examples/quick_start.R` (one MVSK and one MV fit on simulated data) and `tests/` (testthat tests of the engine, with line coverage).
- Added a model card, an external cross-check (MV vs `quadprog` exact QP: gap 7.4 × 10⁻⁹, and MVSK vs SciPy SLSQP with 200 starts: gap 1.8 × 10⁻⁷) and a timing table.
- Fixed: `RUN_ALL.R` would not resume after a crash because `FAILED/INCOMPLETE` matched `COMPLETE` (see `docs/PATCH_NOTES.md`).
