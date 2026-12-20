# Mandi Pulse

[![R-CMD-check](https://github.com/404rush/mandipulse/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/404rush/mandipulse/actions/workflows/R-CMD-check.yaml)
[![daily-update](https://github.com/404rush/mandipulse/actions/workflows/daily-update.yaml/badge.svg)](https://github.com/404rush/mandipulse/actions/workflows/daily-update.yaml)
[![weekly-bulletin](https://github.com/404rush/mandipulse/actions/workflows/weekly-bulletin.yaml/badge.svg)](https://github.com/404rush/mandipulse/actions/workflows/weekly-bulletin.yaml)

An automated early-warning system for tomato, onion and potato (TOP) price
shocks in Indian wholesale markets (mandis), built in R.

Tomato, onion and potato make up a small share of India's consumer price
index, but their prices swing hard enough to move food inflation as a whole.
Mandi Pulse collects daily wholesale prices, combines them with two decades
of history, and flags markets where prices are far from what is normal for
that time of year.

**Read the latest bulletin: <https://404rush.github.io/mandipulse/>**

## Status

| Phase | What it adds | Status |
|---|---|---|
| 1 | Fetch, clean, validate and store daily prices | Done |
| 2 | CEDA history, shock detection, weekly Quarto bulletin on GitHub Pages | Done |
| 3 | Cross-market spillovers (does Lasalgaon lead Azadpur?) and backtested forecasts | Planned |
| 4 | Shiny dashboard, plumber API, Docker | Planned |

## How it works

```mermaid
flowchart LR
  subgraph daily [Every evening]
    A[data.gov.in API] --> B[clean and validate]
    B --> C[(data/raw)]
  end
  subgraph once [Once, then monthly while the key is valid]
    D[CEDA API] --> E[(data/history)]
  end
  subgraph manual [By hand, optional]
    F[Agmarknet CSV exports] --> G[(data/manual)]
  end
  subgraph weekly [Every Monday]
    C & E & G --> H[weekly series per market]
    H --> I[shock detection]
    I --> J[(data/analysis)]
    J --> K[Quarto bulletin on GitHub Pages]
  end
```

Two [targets](https://docs.ropensci.org/targets/) pipelines, declared in
`_targets.yaml`: `_targets.R` (daily fetch) and `pipelines/weekly.R`
(analysis).

### Data

* **Live prices** from data.gov.in, fetched every evening for every mandi
  that reports tomato, onion or potato. Cleaning normalises names, parses
  dates and prices (including values like `"2,400"`) and removes duplicates.
  Validation stops the run on real errors (no rows, missing keys, future
  dates) and logs known Agmarknet quirks (missing modal price, min above
  max) to `data/checks/`.
* **History** from [CEDA](https://ceda.ashoka.edu.in/), Ashoka
  University: daily prices and arrival volumes back to the early 2000s for a
  **panel** of major producing and consuming mandis (`inst/extdata/panel.csv`),
  such as Lasalgaon and Azadpur for onion. Watching both ends of the supply
  chain is how the government's own early-warning portal works too. Panel
  names are matched to CEDA's numeric IDs automatically, and every problem
  is reported at once with the closest names CEDA has.
* **Manual exports.** CEDA's archive lags months behind, and the live feed
  only started in December 2026. Agmarknet "Daily Price Report" CSVs dropped
  into `data/manual/` fill that gap for any market.

Sources are stitched per market: CEDA up to its last date, then live and
manual data, never both for the same day. Several varieties or lots at one
market on one day become their median modal price.

### Shock detection

Each market's prices become a weekly series (Monday to Sunday). Weeks more
than 6 times above or below their neighbours are treated as typing errors,
and gaps of up to 3 weeks are interpolated. Then, for every week:

1. **Seasonal pattern and drift.** A robust STL decomposition of the
   market's history gives its typical yearly pattern and long-run drift.
   Robust fitting stops past crises from becoming part of "normal".
2. **Baseline.** The median seasonally adjusted price over the previous
   year, skipping the latest 4 weeks so a shock that is building does not
   raise its own baseline, moved forward by the drift.
3. **Signal.** The distance from the norm divided by a robust spread
   (scaled MAD) gives a z-score. *Watch*: |z| ≥ 1.5; *alert*: |z| ≥ 2.25;
   both also need a gap of at least 15%. See *Calibration* below for why
   not the textbook 2 and 3.
4. **Stale baselines.** After a gap in the data the last baseline is carried
   forward, confidence drops to "low", and the spread widens at a rate
   learned from how much the market's level normally moves in a year.

Apart from the seasonal pattern and drift, only data available at the time
is used, so the bulletin's **track record** lists alarms the system would
have raised as events unfolded.

### Calibration

**On simulated series** with a known answer, |z| ≥ 2 is crossed in 4.5% of
quiet weeks (the theoretical rate is 4.6%), with or without steady
inflation, and planted spikes of 2x and crashes to 0.4x are flagged from
their first week. The tests in `tests/testthat/test-shocks.R` check this.

**On real prices** the textbook thresholds are too strict. Onion, tomato and
potato prices wander 40 to 60% either side of their seasonal norm even in calm years,
so z = 3 caught only 15% of real crises. `mp_event_check()` scores each
threshold against 9 widely reported crises since 2008
(`inst/extdata/known_events.csv`, 39 market-level cases) using the CEDA
history:

| Spike threshold | Cases caught | Median weeks after start | False alarms per market per year |
|---|---|---|---|
| z ≥ 1.5 (watch) | 82% | 0.9 | 0.90 |
| z ≥ 2 | 67% | 2.3 | 0.34 |
| z ≥ 2.25 (alert) | 59% | 2.3 | 0.19 |
| z ≥ 3 | 15% | 9.0 | 0.01 |

The thresholds were chosen from this same table, so these are in-sample
figures: they describe the trade-off, not future accuracy. The weekly
pipeline recomputes the table as `data/analysis/event_check.csv`. With
these thresholds the 2023 tomato crisis raises an alert at all five tomato
markets, three of them in its first week.

## Setup

1. **data.gov.in key.** Add it under **Settings > Secrets and variables >
   Actions** as `DATA_GOV_IN_API_KEY`.
2. **CEDA key.** Register at <https://api.ceda.ashoka.edu.in/> (email and a
   one-time code) and add the key as `CEDA_API_KEY`. Then run
   **Actions > ceda-refresh > Run workflow** once. It takes about 20 minutes
   because CEDA allows one request every few seconds, and commits the history
   to `data/history/`. Keys expire; when one does, the monthly refresh skips
   with a warning and the saved history stays.
3. **CEDA logo.** CEDA's terms require its logo on charts made from its data.
   Download it from CEDA's
   [API terms page](https://ceda.ashoka.edu.in/api-terms-conditions/) and
   save it as `reports/ceda-logo.png`.
4. **GitHub Pages.** Under **Settings > Pages**, set the source to
   **GitHub Actions**. Then run **Actions > weekly-bulletin > Run workflow**.

Locally, copy `.Renviron.example` to `.Renviron`, fill in the keys and
restart R:

```sh
R -e 'devtools::install()'
R -e 'targets::tar_make()'                                      # daily fetch
Rscript scripts/ceda_backfill.R                                 # CEDA history
R -e 'Sys.setenv(TAR_PROJECT = "weekly"); targets::tar_make()'  # analysis
cd reports && quarto render bulletin.qmd                        # bulletin
```

### Changing the panel

Edit `inst/extdata/panel.csv`. `census_state` and `census_district` use
Census 2011 names, as CEDA does; leave the district blank to search the
whole state. `live_market` is the name as data.gov.in spells it. After a
change, run ceda-refresh again; the coverage table in `data/analysis/`
shows any market whose live name did not match, with suggestions.

## Tests

```r
devtools::test()
```

Every test runs offline. Both APIs are replaced by fake servers built with
`httr2::local_mocked_responses()`, covering paging, CEDA's response format
and its "no data" replies. Shock detection is tested on synthetic series
where the right answer is known.

## Repository layout

```
R/                  package functions
  api.R ceda.R        data.gov.in and CEDA clients
  clean.R validate.R  cleaning and data checks
  panel.R             market panel and name-to-ID matching
  series.R            stitching sources into weekly series
  shocks.R            seasonal norms, z-scores, signals
  analysis.R plot.R   episodes, outputs, charts
tests/testthat/     unit tests, fixtures and fake servers
_targets.R          daily pipeline
pipelines/weekly.R  weekly analysis pipeline
scripts/            CEDA download
reports/            Quarto bulletin
data/raw/           daily snapshots, one folder per arrival date
data/history/       CEDA history for the panel
data/manual/        Agmarknet CSV exports (optional)
data/analysis/      weekly output tables
.github/workflows/  checks, daily fetch, CEDA refresh, weekly bulletin
```

## Data and credits

* Agmarknet, Directorate of Marketing and Inspection, Ministry of
  Agriculture and Farmers Welfare, via the
  [Open Government Data Platform India](https://data.gov.in), under the
  Government Open Data License, India.
* "CEDA Agri Market Data (CEDA-AMD)". Centre for Economic Data & Analysis,
  Ashoka University, <https://ceda.ashoka.edu.in/agmarknet>. Free for
  non-commercial use. CEDA does not endorse this project.

Prices are wholesale, in rupees per quintal (shown per kg in the bulletin);
arrivals are in tonnes.

## Author

Arush Giri ([@404rush](https://github.com/404rush)). Licensed under MIT.

﹏𓊝﹏
