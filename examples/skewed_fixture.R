# Common v18 inputs for the quick start and the external solver checks.
# Source after loading the engine. Keep the RNG sequence and solver order fixed.
cfg <- frozen_config(); cfg$multistart <- 20L                # production uses K = 20 starts
set.seed(42)
n <- 20; T <- 750                                        # 20 stocks, ~3y of daily returns
X <- matrix(rnorm(T * n, 3e-4, 0.012), T, n) + 0.02 * (rexp(T * n) - 1) * (runif(T * n) < 0.05)
colnames(X) <- sprintf("S%02d", 1:n)
est <- make_empirical_estimator(X, cfg)                   # shrunk mean, covariance, co-moments
