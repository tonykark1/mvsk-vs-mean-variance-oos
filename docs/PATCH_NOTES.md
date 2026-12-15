# Patch notes — deterministic rescue revision

- Kept K=20 and the >=18/20 final-validity rule.
- Did **not** relax the failure threshold to 17/20.
- Added deterministic polishing of failed start families from interior restart points.
- Nonconverged solutions remain ineligible.
- Added primary-vs-final convergence fields to every solver audit.
- Added rescue counts to compact solver summaries.
- Added a known-failure replay gate covering U=46..50 of 3y/3m / period 1 / N=100, the region where the prior full run stopped.
- Known-failure replay benchmarks any repaired K=20 failure against K=40 using the unchanged 1e-5 objective-gap threshold.
- Added rescue-use tables and figures to REPORT_PLUS.
- Full corrected run writes to a fresh `mvsk_v18_FINAL_RESCUE` directory.

## Report-stage patch (2026-10-05)

- `scripts/03_report_plus.R` crashed after the full optimiser run had finished (`object 'N' not found` in an `aggregate` call). It was patched and re-run, together with `04_final_audit.R`, by hand.
- The shipped `03_report_plus.R` is the patched version. Its SHA-256 therefore differs from the entry in `PACKAGE_MANIFEST.csv`, which was written before the patch. All other files match the manifest.
- The optimiser engine (`mvsk_full_universe_experiment_v18_STRICT_SOLVER.R`, SHA-256 `9db6de0e…`) and all optimiser outputs are unaffected.
- In this repository the package's original `README.md` lives at `docs/PACKAGE_README_v18.md` (same bytes). The root `README.md` is new.

## Restart-guard patch (2026-12-15)

- `RUN_ALL.R` decided whether an existing full-run folder was finished by searching its `STATUS.txt` for `COMPLETE`. A crashed run writes `FAILED/INCOMPLETE: …`, which also contains `COMPLETE`, so every attempt to resume after a crash stopped with "belongs to a different numerical protocol/code version". The same bug stalled the v19 follow-up run for a day before it was found.
- The guard now stops only when the status says `COMPLETE` and not `FAILED`. A crashed run therefore resumes from its checkpoints, which the engine still checks against the code and input hashes.
- This did not affect the published v18 run, which never crashed in its final pass. `RUN_ALL.R` now differs from its `PACKAGE_MANIFEST.csv` hash, in the same way as `03_report_plus.R`.
