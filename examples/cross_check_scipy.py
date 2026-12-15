"""External cross-check, part 2 (Python/SciPy). Run after examples/cross_check.R.

The MVSK objective is re-implemented here from its definition (not translated
from the engine) and maximised with SciPy's SLSQP from 200 random starts:

  U(w) = A*mu'w - lambda*A*w'Sigma*w + xi*hm_scale*(eta*skew(Rw) - kurt_penalty*max(eta*exkurt(Rw), 0))

with skew/exkurt = mean(z^3), mean(z^4) - 3 where z is standardised with the
n-1 standard deviation (the engine's definition), 0 <= w <= 0.15 and sum(w) = 1.
"""
import time
import numpy as np
from scipy.optimize import minimize

d = "results/cross_check/"
R = np.loadtxt(d + "inputs_returns.csv", delimiter=",", skiprows=1)
S = np.loadtxt(d + "inputs_sigma.csv", delimiter=",", skiprows=1)
mw = np.loadtxt(d + "inputs_mu_and_engine_w.csv", delimiter=",", skiprows=1)
mu, w_engine = mw[:, 0], mw[:, 1]
p = {k: float(v) for k, v in (l.strip().split(",") for l in open(d + "inputs_params.csv"))}
A, lam, eta, hs, kp, cap = (p[k] for k in ("annualization", "lambda_var", "hm_eta", "hm_scale", "kurt_penalty", "max_weight"))
XI, n = 2.0, len(mu)

def utility(w):
    r = R @ w
    z = (r - r.mean()) / r.std(ddof=1)
    skew, exk = eta * np.mean(z**3), eta * (np.mean(z**4) - 3.0)
    return A * mu @ w - lam * A * w @ S @ w + XI * hs * (skew - kp * max(exk, 0.0))

rng = np.random.default_rng(20261215)
cons = ({"type": "eq", "fun": lambda w: w.sum() - 1.0},)
best, t0 = None, time.perf_counter()
for k in range(200):
    w0 = np.full(n, 1 / n) if k == 0 else rng.dirichlet(np.full(n, rng.choice([0.6, 1, 2, 4])))
    w0 = np.clip(w0, 1e-4, cap - 1e-4); w0 /= w0.sum()
    res = minimize(lambda w: -utility(w), w0, method="SLSQP", bounds=[(0, cap)] * n,
                   constraints=cons, options={"ftol": 1e-12, "maxiter": 1000})
    if res.success and (best is None or -res.fun > -best.fun):
        best = res
secs = time.perf_counter() - t0
u_eng_py = utility(w_engine)
row = {
    "check": "MVSK: engine SOLNP (K=20) vs SciPy SLSQP (200 starts), objective re-implemented",
    "engine_utility_R": p["engine_mvsk_utility"],
    "engine_utility_recomputed_python": u_eng_py,
    "objective_implementation_gap": u_eng_py - p["engine_mvsk_utility"],
    "scipy_best_utility": -best.fun,
    "utility_gap_scipy_minus_engine": -best.fun - u_eng_py,
    "max_abs_weight_diff": float(np.max(np.abs(best.x - w_engine))),
    "engine_seconds": p["engine_mvsk_seconds"], "external_seconds": secs,
}
for k, v in row.items():
    print(f"{k:34s} {v:.4g}" if isinstance(v, float) else f"{k:34s} {v}")
with open(d + "mvsk_vs_scipy.csv", "w") as f:
    f.write(",".join(row) + "\n" + ",".join(f'"{v}"' if isinstance(v, str) else repr(v) for v in row.values()) + "\n")
