# Quick start: one MVSK fit and one MV fit with the frozen v18 solver protocol,
# on simulated skewed returns (no price data needed). Run from the repo root:
#   Rscript examples/quick_start.R
source("scripts/mvsk_full_universe_experiment_v18_STRICT_SOLVER.R")  # defines functions only
cfg <- frozen_config(); cfg$multistart <- 20L                # production uses K = 20 starts
set.seed(42)
n <- 20; T <- 750                                        # 20 stocks, ~3y of daily returns
X <- matrix(rnorm(T * n, 3e-4, 0.012), T, n) + 0.02 * (rexp(T * n) - 1) * (runif(T * n) < 0.05)
colnames(X) <- sprintf("S%02d", 1:n)
est <- make_empirical_estimator(X, cfg)                   # shrunk mean, covariance, co-moments
fits <- list(MVSK = optimize_with_estimator(est, xi = 2, cfg),        # 20 interior starts
             MV   = optimize_with_estimator(est, xi = 0, cfg))
print(t(sapply(fits, function(f) c(
  ann_mean = f$ann_mean, ann_vol = f$ann_vol, skew = f$skew, ex_kurt = f$excess_kurtosis,
  max_weight = max(f$weights), holdings = sum(f$weights > 1e-4),
  valid_starts = f$n_final_valid, best_start = f$best_start))), digits = 3)
