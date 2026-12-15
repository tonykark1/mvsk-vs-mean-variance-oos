# External cross-check, part 1 (R). Run from the repo root:
#   Rscript examples/cross_check.R && python examples/cross_check_scipy.py
# Uses the quick-start data. MV is checked against quadprog's exact QP.
# The estimates and the engine's MVSK solution are exported for an independent
# SciPy re-optimisation (part 2).
source("scripts/mvsk_full_universe_experiment_v18_STRICT_SOLVER.R")
cfg <- frozen_config(); cfg$multistart <- 20L
set.seed(42); n <- 20; T <- 750
X <- matrix(rnorm(T * n, 3e-4, 0.012), T, n) + 0.02 * (rexp(T * n) - 1) * (runif(T * n) < 0.05)
colnames(X) <- sprintf("S%02d", 1:n)
est <- make_empirical_estimator(X, cfg)
t_mv   <- system.time(mv   <- optimize_with_estimator(est, xi = 0, cfg))[["elapsed"]]
t_mvsk <- system.time(mvsk <- optimize_with_estimator(est, xi = 2, cfg))[["elapsed"]]

# MV utility = A*mu'w - lambda*A*w'Sigma*w  ->  quadprog minimises 1/2 w'Dw - d'w
A <- cfg$annualization
D <- 2 * cfg$lambda_var * A * est$Sigma; d <- A * est$mu
Amat <- cbind(rep(1, n), diag(n), -diag(n)); bvec <- c(1, rep(0, n), rep(-cfg$max_weight, n))
t_qp <- system.time(qp <- quadprog::solve.QP(D, d, Amat, bvec, meq = 1))[["elapsed"]]
u <- function(w, xi) mvsk_utility_est(w, est, xi, cfg)
mv_rows <- data.frame(check = "MV: engine SOLNP vs quadprog exact QP",
  engine_utility = u(mv$weights, 0), external_utility = u(qp$solution, 0),
  utility_gap = u(qp$solution, 0) - u(mv$weights, 0),
  max_abs_weight_diff = max(abs(mv$weights - qp$solution)),
  engine_seconds = t_mv, external_seconds = t_qp)
print(mv_rows, digits = 4)
dir.create("results/cross_check", showWarnings = FALSE)
write.csv(mv_rows, "results/cross_check/mv_vs_quadprog.csv", row.names = FALSE)
write.csv(est$hm_returns, "results/cross_check/inputs_returns.csv", row.names = FALSE)
write.csv(est$Sigma, "results/cross_check/inputs_sigma.csv", row.names = FALSE)
write.csv(data.frame(mu = est$mu, engine_mvsk_w = mvsk$weights), "results/cross_check/inputs_mu_and_engine_w.csv", row.names = FALSE)
writeLines(c(sprintf("hm_eta,%.17g", est$hm_eta), sprintf("lambda_var,%.17g", cfg$lambda_var),
  sprintf("hm_scale,%.17g", cfg$hm_scale), sprintf("kurt_penalty,%.17g", cfg$kurt_penalty),
  sprintf("annualization,%.17g", A), sprintf("max_weight,%.17g", cfg$max_weight),
  sprintf("engine_mvsk_utility,%.17g", u(mvsk$weights, 2)), sprintf("engine_mvsk_seconds,%.17g", t_mvsk)),
  "results/cross_check/inputs_params.csv")
