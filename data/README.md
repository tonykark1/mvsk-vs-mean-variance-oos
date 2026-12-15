# Data

## In this folder

| File | What it is | Source / licence |
|---|---|---|
| `wikipedia_current_constituents_used.csv`, `wikipedia_historical_changes_used.csv` | S&P 500 constituents and the dated change history used to rebuild point-in-time membership | Wikipedia, "List of S&P 500 companies", CC BY-SA 4.0 |
| `exact_membership_count_by_cutoff.csv`, `exact_pit_population_by_cutoff.csv`, `exact_rebalance_calendar.csv` | rebuilt membership counts, eligible population and rebalance dates | derived from the files above |
| `exact_pit_missing_cached_tickers.csv`, `exact_pit_dropped_return_only_ids.csv`, `EXACT_PIT_PREPROCESS_AUDIT.csv`, `EXACT_PIT_README.txt` | preprocessing audit: which historical members had no price history and were dropped | derived |
| `provenance.csv` | vendor, version, extraction time and data-quality flags (`pit_verified=APPROXIMATE`, `survivorship_free=FALSE`, `delisting_complete=FALSE`) | — |
| `INPUT_HASHES.csv` | SHA-256 of **every** frozen input file, including those not committed here | — |

## Not in this folder

| File | Size | Why it is missing |
|---|---|---|
| `returns.csv` | 100 MB | daily returns built from Yahoo Finance adjusted prices; Yahoo's terms do not allow redistribution |
| `security_master.csv` | 3.6 MB | contains Yahoo prices and dollar volume (ADV60) at each cutoff |
| `calendar.csv` | 0.1 MB | trading calendar with a daily risk-free rate; left out until its source licence is confirmed |

## Getting the inputs

- **Exact reproduction:** place the frozen input files in `<project>/mvsk_v17_FINAL/free_inputs_exact/` and check them against `INPUT_HASHES.csv`. `RUN_ALL.R` and the pilot gate refuse to run if the input hashes differ.
- **Rebuilding from scratch:** the engine's `free` / `free_exact` modes download prices through `quantmod` and rebuild the files. Yahoo revises adjusted prices and drops dead tickers over time, so a fresh download **will not match the hashes**. A rebuilt run is a robustness rerun, not an exact reproduction.

## Known limitations

These come from `EXACT_PIT_README.txt`:

- a ticker is not a permanent security identifier;
- Yahoo is incomplete for dead or delisted securities, and true delisting returns are unavailable;
- historical sectors are incomplete;
- ADV60 is a liquidity/size proxy, not historical market capitalisation.
