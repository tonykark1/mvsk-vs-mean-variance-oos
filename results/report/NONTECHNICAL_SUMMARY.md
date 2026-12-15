# Non-technical results summary

## What was tested
The experiment forms persistent random universe tracks of 20, 50 and 100 securities from exact effective-date historical S&P 500 membership. Each track is initially stratified by sector where known and ADV60 liquidity tercile; thereafter every still-eligible name is retained and only ineligible names are replaced from the current PIT pool. The same frozen MVSK rule is compared with mean–variance allocation across three estimation/holding horizons.

## Headline evidence
The mean MVSK return difference is positive in 4 of 9 horizon × portfolio-size cells. The mean Sharpe difference is positive in 1 of 9 cells.
The primary table reports hierarchical bootstrap intervals and multiplicity-adjusted p-values. Repeated random universes increase cross-sectional coverage but do not create additional independent market histories.

## Why the secondary analyses matter
Skew-only and kurtosis-only portfolios test which higher moment carries the result. Information placebos shuffle higher-moment asset identities while leaving mean and covariance estimates unchanged. Estimator diagnostics show how concentrated the fourth-moment information is in a small number of observations.

## Interpretation constraint
This remains historical follow-up robustness because the tested observations do not post-date the protocol lock. It is not fresh prospective confirmation.

## Main limitations
Results depend on the integrity of the point-in-time security master, delisting-return treatment, market-data provenance and the frozen eligibility filters. Mechanism regressions are exploratory associations, not causal explanations.
