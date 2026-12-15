# Engine tests. Run from the repo root:  Rscript tests/run_tests.R
# Assumes the engine's functions are already defined (run_tests.R sources them).
library(testthat)

test_that("built-in engine self-test passes", {
  expect_no_error(self_test())
})

test_that("an MVSK fit follows the frozen K = 20 protocol", {
  cfg <- frozen_config(); cfg$multistart <- 20L
  set.seed(7)
  X <- matrix(rnorm(500 * 20, 3e-4, 0.012), 500, 20); colnames(X) <- sprintf("S%02d", 1:20)
  est <- make_empirical_estimator(X, cfg)
  f <- optimize_with_estimator(est, xi = 2, cfg)
  expect_equal(sum(f$weights), 1, tolerance = 1e-8)
  expect_true(all(f$weights >= -1e-10 & f$weights <= cfg$max_weight + 1e-8))
  expect_gte(f$n_final_valid, 18L)
  st <- make_optimizer_starts(20L, cfg, seed = 1L)
  expect_true(all(vapply(st, function(w) min(w) > 0 && max(w) < cfg$max_weight, logical(1))))
})

test_that("the information placebo keeps mean and covariance", {
  cfg <- frozen_config(); set.seed(3)
  X <- matrix(rnorm(300 * 10, 0, 0.01), 300, 10)
  e <- make_empirical_estimator(X, cfg); s <- shuffle_hm(e, 5)$est
  expect_identical(e$mu, s$mu); expect_identical(e$Sigma, s$Sigma)
})
