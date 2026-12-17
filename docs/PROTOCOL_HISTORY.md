# How the numerical protocol got here

The economic model (objective, shrinkage, constraints, costs, universes, horizons, bootstrap, placebos) was locked on 2026-09-10/11 and has not changed since. Everything below changed only *how well the optimiser solves that fixed problem*, and each change was forced by a failed check.

| Step | What happened | What changed |
|---|---|---|
| v17 | 8 SOLNP starts, 7 of them random and mostly on the boundary, with frequent non-convergence. An interior-start audit showed this could change the selected MVSK optimum. | Strictly interior, deterministic start families. |
| First corrected gate | Best-of-20 beat best-of-8 by up to 5.0 × 10⁻⁵, so 8 good starts were still not enough. | More starts. |
| Adaptive gate | A calibration set picked K = 12. On an independent holdout, best-of-20 beat it by 5.4 × 10⁻⁵. | Stop tuning K. Fix K = 20 and test it against a doubled reference. |
| 20-vs-40 gate | On 27 fresh episodes the max gap was 1.2 × 10⁻⁷, against a 10⁻⁵ threshold, and MV matched the convex QP. **PASS.** | Rule frozen: K = 20, at least 18/20 valid starts. |
| First full run (`mvsk_v18_FINAL`) | Passed the gate and the U = 2 pilot, then stopped at 245/13,800 on a fit with **17/20** valid starts. Marked FAILED/INCOMPLETE, and nothing from it is analysed. | — |
| Deterministic rescue | 18/20 kept. Failed start families are re-polished from fixed interior points (85/15 projected iterate, then 90/10, 75/25 and 50/50 start–equal-weight mixes), with the same objective and tolerance. | New known-failure replay gate: reproduce 17/20, repair it to 20/20, check against 40 starts (gap 8.2 × 10⁻⁹). **PASS.** |
| Final run (`mvsk_v18_FINAL_RESCUE`) | Complete. 139,700 fits. Rescue used in 83 (0.06%), all fits 20/20 after rescue, 0 fallbacks. Audit PASS. | — |
| Report stage | `03_report_plus.R` crashed after the optimiser finished (`object 'N' not found`). It was patched and re-run with the final audit by hand. Optimiser outputs were not touched. | Patched script shipped, hash difference documented in `PATCH_NOTES.md`. |
| Clean rerun (2026-11-29 → 12-03) | Unmodified pipeline, one command, into a new folder, including the report and audit stages that were run by hand the first time. Gates PASS again. 24,194 / 24,272 files byte-identical, including all report tables, multiplicity results and the audit. The other 78 hold timestamps or paths. | Reproduction confirmed. |

The v17 → v18 correction changed the sign of 2–7% of episode-level outcomes (`results/report_plus/tables/v17_v18_correction_impact_summary.csv`). The solver work mattered for individual episodes. The headline, no return or Sharpe difference surviving multiplicity control, is the same under v17 and v18.
