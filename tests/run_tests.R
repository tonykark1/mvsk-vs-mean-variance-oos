# Run the engine tests:            Rscript tests/run_tests.R
# Run them with line coverage:     Rscript tests/run_tests.R --coverage
# (--coverage also rewrites tests/coverage-badge.json for the README badge)
engine <- "scripts/mvsk_full_universe_experiment_v18_STRICT_SOLVER.R"
tests  <- "tests/test_engine.R"
if ("--coverage" %in% commandArgs(trailingOnly = TRUE)) {
  cov <- covr::file_coverage(engine, tests)
  pct <- covr::percent_coverage(cov)
  cat(sprintf("Engine line coverage: %.1f%%\n", pct))
  col <- if (pct >= 80) "brightgreen" else if (pct >= 60) "yellow" else if (pct >= 40) "orange" else "red"
  writeLines(sprintf('{"schemaVersion":1,"label":"coverage","message":"%.0f%%","color":"%s"}', pct, col),
             "tests/coverage-badge.json")
} else {
  source(engine)
  testthat::test_file(tests, reporter = "summary", stop_on_failure = TRUE)
}
