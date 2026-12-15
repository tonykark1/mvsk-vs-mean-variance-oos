# Output catalog — deterministic rescue revision

## 1. 20-vs-40 solver gate

Directory: `mvsk_v18_SOLVER_GATE_20v40_RESCUE`

Includes the fresh 27-episode saturation evidence, per-start audits, start geometry, convergence-by-start diagnostics, basin-discovery diagnostics, MV-vs-QP control and gate figures. The per-start audit now includes primary and post-rescue convergence fields.

## 2. Known 17/20 failure replay

Directory: `mvsk_v18_KNOWN_FAILURE_REPLAY_RESCUE`

- `KNOWN_FAILURE_REPLAY_STATUS.txt`
- `KNOWN_FAILURE_REPLAY_GATES.csv`
- `KNOWN_FAILURE_REPLAY_SUMMARY.csv`
- `KNOWN_FAILURE_REPLAY_PER_START.csv`

This specifically replays the deterministic U=46..50 region in 3y/3m / period 1 / N=100 where the prior full run stopped after the 245th printed progress point.

## 3. U=2 integration smoke

Directory: `mvsk_v18_SMOKE_K20_RESCUE`

Verifies checkpoint/resume, exact input reuse, numerical rescue, inference, placebos and standard report generation together.

## 4. Full experiment

Directory: `mvsk_v18_FINAL_RESCUE`

Frozen full specification:

- U=100
- B=5000
- 19 placebos
- N=20/50/100
- 3y/3m, 5y/6m, 5y/12m
- K=20 start families
- deterministic rescue of failed primary start families
- >=18/20 final valid starts required for every optimized fit

## 5. REPORT_PLUS additions

In addition to the prior extended report:

- deterministic-rescue usage by design/N/model;
- global rescue summary;
- primary-vs-post-rescue validity counts;
- rescue-use histogram for primary MVSK;
- exact known-failure replay evidence copied into the report tables;
- all existing solver-basin, U-convergence, turnover/cost, concentration, placebo, v17-v18 correction and mechanism outputs.

## 6. Final audit

Directory: `mvsk_v18_FINAL_RESCUE/FINAL_AUDIT`

The final audit verifies:

- run completion;
- U=100, B=5000, 19 placebos;
- K=20;
- deterministic rescue fields frozen;
- no fallback portfolios;
- selected solutions always convergence==0;
- every solver fit retains >=18/20 valid starts after rescue;
- primary-vs-final convergence and total rescue usage are disclosed.
