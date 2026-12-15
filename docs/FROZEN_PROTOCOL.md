# Frozen numerical protocol — deterministic rescue revision

## Reason for revision

The previous K=20 protocol passed the fresh 20-vs-40 numerical gate and the U=2 integration smoke test, but the full U=100 experiment later encountered one fit with only **17/20** valid converged starts and correctly stopped.

The `18/20` requirement is **not lowered**.

## Production solver

- SOLNP
- 20 deterministic, strictly interior start families
- only finite, feasible `convergence == 0` solutions may compete
- minimum final valid starts: **18/20**
- no fallback to a nonconverged solution or raw starting portfolio

## Deterministic rescue for a failed primary start family

If a primary start fails, attempt in this order:

1. finite returned iterate, projected to the capped simplex, then `0.85 * returned + 0.15 * EW`;
2. `0.90 * original_start + 0.10 * EW`;
3. `0.75 * original_start + 0.25 * EW`;
4. `0.50 * original_start + 0.50 * EW`.

All rescue starts must remain strictly interior. The objective, constraints and SOLNP tolerance remain unchanged. The first valid rescue replaces only the failed start family.

## Pre-full gates

1. K=20 vs K=40 fresh numerical saturation gate; material gap threshold remains `1e-5`.
2. Known-failure replay gate must reproduce the previous `<18/20` primary failure class, rescue it to `>=18/20`, and show best-of-40 does not materially improve on repaired best-of-20.
3. U=2 end-to-end integration smoke test.

## Full experiment

- U = 100
- B = 5000
- placebos = 19
- N = 20, 50, 100
- 3y/3m, 5y/6m, 5y/12m

No economic/statistical specification is changed from the prior corrected v18 protocol.
