# Mandi Pulse

[![R-CMD-check](https://github.com/404rush/mandipulse/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/404rush/mandipulse/actions/workflows/R-CMD-check.yaml)
[![daily-update](https://github.com/404rush/mandipulse/actions/workflows/daily-update.yaml/badge.svg)](https://github.com/404rush/mandipulse/actions/workflows/daily-update.yaml)

An automated early-warning system for tomato, onion and potato (TOP) price
shocks in Indian wholesale markets (mandis), built in R.

Tomato, onion and potato make up a small share of India's consumer price
index, but their prices swing hard enough to move food inflation as a whole.
Mandi Pulse collects daily wholesale prices from Agmarknet, checks them,
and keeps a growing history that later phases use to spot shocks early.

## Status

**Phase 1 (this release): data pipeline.** Every evening a GitHub Action
fetches the day's TOP prices from the data.gov.in API, cleans and validates
them, and commits them to this repo as dated Parquet files.

| Phase | What it adds | Status |
|---|---|---|
| 1 | Fetch, clean, validate and store daily prices | Done |
| 2 | Shock detection (STL residuals, arrival drops) and a weekly Quarto bulletin | Planned |
| 3 | Cross-market spillovers (does Lasalgaon lead Azadpur?) and backtested forecasts | Planned |
| 4 | Shiny dashboard, plumber API, Docker | Planned |

## How it works

```mermaid
flowchart LR
  A[data.gov.in API] --> B[mp_fetch_watchlist]
  B --> C[mp_clean_prices]
  C --> D[mp_validate_prices]
  D --> E[mp_log_checks]
  D --> F{mp_assert_valid}
  F -->|pass| G[mp_write_snapshot]
  G --> H[(data/raw Parquet)]
  H --> I[mp_daily_summary]
```

The pipeline is defined with [targets](https://docs.ropensci.org/targets/)
in `_targets.R`.

* **Fetching** makes one filtered request per commodity, pages through
  results, and retries with backoff on failures.
* **Cleaning** normalises field names, squashes stray whitespace, parses
  dates and prices (including values like `"2,400"`), and removes duplicate
  rows for the same market, commodity, variety and grade on the same day.
* **Validation** sorts problems into two levels. Errors (no rows, missing
  keys, duplicate keys, dates in the future) stop the run. Warnings (missing
  modal price, prices of zero or less, min above max) are counted and
  logged, because Agmarknet has these quirks and hiding them would hide
  information.
* **Storage** writes one Parquet file per arrival date. Rerunning on the
  same day merges with what is already saved and keeps the newest row, so
  the job is safe to retry.

## Quick start

```r
# 1. Install dependencies
install.packages(c("dplyr", "httr2", "rlang", "tibble", "nanoparquet", "targets"))

# 2. Add your API key: copy .Renviron.example to .Renviron and fill it in,
#    then restart R.

# 3. Install this package and run the pipeline
devtools::install()
targets::tar_make()

# Or use the functions directly
library(mandipulse)
raw <- mp_fetch_all(filters = list(commodity = "Onion", "state.keyword" = "Maharashtra"))
prices <- mp_clean_prices(raw)
mp_validate_prices(prices)
```

To run the daily job on GitHub, add your key under
**Settings > Secrets and variables > Actions** as `DATA_GOV_IN_API_KEY`.

## Tests

```r
devtools::test()
```

The tests run offline. API calls are mocked with
`httr2::local_mocked_responses()`, including a fake server that checks the
pagination logic, and a fixture file mirrors the real response format.

## Repository layout

```
R/                  package functions (api, parse, clean, validate, store, summary)
tests/testthat/     unit tests and fixtures
_targets.R          the pipeline
data/raw/           daily Parquet snapshots, one folder per arrival date
data/checks/        log of every validation run
data/summary/       daily median prices per commodity
.github/workflows/  CI checks and the daily update job
```

## Data and credits

Price data comes from the Agmarknet portal (Directorate of Marketing and
Inspection, Ministry of Agriculture and Farmers Welfare) via the
[Open Government Data Platform India](https://data.gov.in), resource
"Current Daily Price of Various Commodities from Various Markets (Mandi)",
under the Government Open Data License, India. Prices are wholesale, in
rupees per quintal.

## Author

Arush Giri ([@404rush](https://github.com/404rush)). Licensed under MIT.

﹏𓊝﹏
