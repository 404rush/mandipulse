# Mandi Pulse

[![R-CMD-check](https://github.com/404rush/mandipulse/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/404rush/mandipulse/actions/workflows/R-CMD-check.yaml)
[![daily-update](https://github.com/404rush/mandipulse/actions/workflows/daily-update.yaml/badge.svg)](https://github.com/404rush/mandipulse/actions/workflows/daily-update.yaml)
[![weekly-bulletin](https://github.com/404rush/mandipulse/actions/workflows/weekly-bulletin.yaml/badge.svg)](https://github.com/404rush/mandipulse/actions/workflows/weekly-bulletin.yaml)
[![docker](https://github.com/404rush/mandipulse/actions/workflows/docker.yaml/badge.svg)](https://github.com/404rush/mandipulse/actions/workflows/docker.yaml)

An automated early-warning system for tomato, onion and potato (TOP) price
shocks in Indian wholesale markets (mandis), built in R.

Tomato, onion and potato make up a small share of India's consumer price
index, but their prices swing hard enough to move food inflation as a whole.
Mandi Pulse collects daily wholesale prices, combines them with two decades
of history, flags markets where prices are far from what is normal for that
time of year, warns which markets a shock is likely to reach next, and
forecasts the next four weeks. A panel of 13 key markets gets the full
treatment; every other mandi in India that reports these crops is checked
against its own seasonal norm too. Results are published as a weekly bulletin,
an interactive Shiny dashboard and a REST API, packaged in one Docker image.

**Read the latest bulletin: <https://404rush.github.io/mandipulse/>**  
**Open the live dashboard: <https://404rush.shinyapps.io/mandipulse/>**  
**Get alerts on Telegram: <https://t.me/mandipulseupdates>**  
**Questions about what MandiPulse can and cannot show: [FAQ.md](FAQ.md)**

## Status

| Phase | What it adds | Status |
|---|---|---|
| 1 | Fetch, clean, validate and store daily prices | Done |
| 2 | CEDA history, shock detection, weekly Quarto bulletin on GitHub Pages | Done |
| 3 | Cross-market spillovers (does Lasalgaon lead Azadpur?) and backtested forecasts | Done |
| 4 | Shiny dashboard, plumber API, Docker image built and tested in CI | Done |
| 5 | All-India coverage, history from data.gov.in, arrivals as an early warning, out-of-sample validation and benchmark models | Done (1.1.0) |
| 6 | Honest scoring: real-time alert history, strict leakage test, significance tests, permanent forecast log, Telegram alerts | Done (1.2.0; alerts hardened in 1.2.1) |
| 7 | Launch polish: impossible prices filtered, stale readings and arrivals hidden, tidier names and text, phone layout, Docker version tags | Done (1.3.0) |
| 8 | Data quality: repeated prices left out of the all-India screen, a public list of every dropped record | Done (1.4.0) |
| 9 | Closing known gaps: borrowed seasonal norms for short-history markets, daily health check, a reproduction workflow, rainfall at the producing hubs, a clear wholesale-only scope | Done (1.5.0) |
| 10 | Net price at nearby mandis; an accuracy page with range calibration and the live forecast record | Done (1.6.0) |
| 11 | A data-quality grade for every market, a map of India, why each forecast moved, which market links hold over time, heat at the hubs, rain traced to distant markets, government measures on the charts | Done (1.7.0) |
| 12 | Harder checks: the rules frozen and scored apart from then on, alerts tested on spikes found by a fixed rule, ranges and year-by-year tests for the forecast gain, the two history sources compared, accuracy with patchy data, reporting coverage, and what an alert means stated everywhere; an FAQ | Done (1.8.0) |

Every change is listed in [NEWS.md](NEWS.md), the changelog. Ideas accepted for later
versions, and the ones turned down, are in [ROADMAP.md](ROADMAP.md). Common
questions about its limits are answered in [FAQ.md](FAQ.md).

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
  subgraph backfill [Once, then daily]
    O[data.gov.in history API] --> P[(data/ogd)]
  end
  subgraph manual [By hand, optional]
    F[Agmarknet CSV exports] --> G[(data/manual)]
  end
  subgraph weekly [Every Monday]
    C & E & G & P --> H[weekly series per market]
    C & G & P --> Q[all-India signals]
    H --> I[shock detection]
    H --> L[spillovers]
    H --> M[forecasts and backtest]
    I & L --> N[ripple watch]
    I & M & N & Q --> J[(data/analysis)]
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
* **History for every market** from data.gov.in's "Variety-wise Daily Market
  Prices" resource: the same Agmarknet records, for every reporting mandi,
  going back years and updated daily, with the same API key. The
  `ogd-backfill` workflow fetches one crop and one day per request (about
  750 records), saves progress as it goes and carries on where it stopped.
  It fills the gap between CEDA's last date (October 2025) and the live feed
  (December 2026), and covers markets the daily feed lacks, such as Kolar.
  About 150 KB per crop per month as Parquet.
* **Manual exports.** Agmarknet "Daily Price Report" CSVs dropped into
  `data/manual/` can fill gaps for any market.
* **Names.** Agmarknet renamed many markets when it moved to a new portal in
  November 2025 ("Bangalore" became "Bengaluru APMC"). The panel's
  `live_aliases` column lists other spellings; the coverage table in
  `data/analysis/` shows any market that matches nothing.

Sources are stitched per market: CEDA up to its last date, then live,
backfilled and manual data, never CEDA and the others for the same day. A
record that appears in both the daily feed and the backfill counts once. Several varieties or lots at one
market on one day become their median modal price.

A few mandis report impossible prices: Patti APMC and Rania APMC report
Rs 0.01 per quintal for all three crops, and one record says millions of
rupees per kg. A record more than 10 times above or below the national
median for that crop on that day is dropped (about 0.3% of records). Real
extremes stay well inside this: during the 2023 tomato crisis, 99.9% of
tomato records were within 2.6 times the national median for their day.
Every dropped record is listed, by market and crop, in
`data/analysis/data_quality.csv` (rule `impossible_price`), with how many
records, the first and last date and the typical dropped price. Markets
with a drop in the last year are listed.

### Shock detection

Each market's prices become a weekly series (Monday to Sunday). Weeks more
than 6 times above or below the weeks on either side are treated as typing
errors, and gaps of up to 3 weeks are interpolated. (The outlier filter
looks at the weeks after as well as before. A filter that only looked back
would have deleted 16 real weeks of the panel's history, including the peak
of the 2023 tomato crisis; the centred filter has flagged none, and the
leakage test below checks it cannot affect a forecast.) Then, for every week:

1. **Seasonal pattern and drift.** A robust STL decomposition of the
   market's history gives its typical yearly pattern and long-run drift.
   Robust fitting stops past crises from becoming part of "normal". The
   drift is capped at a factor of 1.2 a year (up 20% or down 17%): with
   only two or three years of history it is mostly noise, and projecting
   a steep one forward gave some all-India markets a "normal" below any
   price they had ever had. The 13 panel markets, with about 20 years each,
   drift between 3% and 15% a year, so the cap does not affect them.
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

For this week's reading, everything above uses only the past. For past
weeks, the seasonal pattern, drift and spread would have been fitted with
hindsight, so every historical score (the calibration below, the track
record, the arrivals check) uses `mp_detect_shocks(realtime = TRUE)`
instead: each calendar year is judged with a pattern, drift and spread
fitted only on the years before it, and gap-filled weeks are not scored
(they are only known once the next real price arrives). Versions before
1.2.0 scored history with hindsight; the real-time figures below catch
slightly more crises but raise about twice as many false alarms.

### Calibration

**On simulated series** with a known answer, |z| ≥ 2 is crossed in 4.5% of
quiet weeks (the theoretical rate is 4.6%), with or without steady
inflation, and planted spikes of 2x and crashes to 0.4x are flagged from
their first week. The tests in `tests/testthat/test-shocks.R` check this.

**On real prices** the textbook thresholds are too strict. Onion, tomato and
potato prices wander 40 to 60% either side of their seasonal norm even in calm years,
so z = 3 caught only 26% of real crises. `mp_event_check()` scores each
threshold against 9 widely reported crises since 2008
(`inst/extdata/known_events.csv`, 38 market-level cases with three years of
history before them), using the CEDA history scored in real time:

| Spike threshold | Cases caught | Median weeks after start | False alarms per market per year |
|---|---|---|---|
| z ≥ 1.5 (watch) | 82% | 0.9 | 1.02 |
| z ≥ 2 | 71% | 2.3 | 0.62 |
| z ≥ 2.25 (alert) | 63% | 2.4 | 0.36 |
| z ≥ 3 | 26% | 4.8 | 0.11 |

Alerts come a median of 2.4 weeks after a crisis begins: the shock detector
confirms that a crisis is under way, it does not predict one. Early warning
comes from the forecasts, the ripple watch and arrivals (below).

**Out of sample.** `mp_event_validation()` asks the honest question: had
the threshold been chosen without a crisis, would it have caught it?
Leaving out one crisis at a time, it picks the threshold with the best F1
(the balance of recall and precision) on the other eight, then scores the
crisis left out. The answer was z = 2.25 all nine times, so the alert
level does not depend on any single crisis, and it caught 63% of the
held-out cases (24 of 38). It missed the late-2020 potato spike entirely.
At that level at least 31% of alarm episodes start inside a known crisis.
That is a lower bound, because the list of crises leaves out smaller real
spikes. Nine crises is a small sample, so these figures are rough:

| Threshold | Recall | Precision (lower bound) | F1 |
|---|---|---|---|
| z ≥ 1.5 | 82% | 17% | 0.29 |
| z ≥ 2 | 71% | 23% | 0.35 |
| z ≥ 2.25 | 63% | 31% | 0.41 |
| z ≥ 2.5 | 45% | 29% | 0.35 |
| z ≥ 3 | 26% | 35% | 0.30 |

The weekly pipeline recomputes these tables in `data/analysis/`. With these
thresholds the 2023 tomato crisis raised an alert at four of the five tomato
markets (all but Pune), the first at Azadpur two weeks after it began.

**Spikes nobody picked.** The 9 crises were chosen by hand and in view
while the thresholds were set, so catching them proves little.
`mp_objective_events()` finds spikes with a rule fixed in advance: a
market's price at least 30% higher than four weeks earlier, and at least
30% above its median price for the same calendar month in the three years
before (a new spike in the same market needs a 13-week break). The second
condition was added after a first run on rises alone showed that 38% of
them were prices recovering from a glut back to normal, which the method
rightly ignores; both definitions are reported. `mp_objective_check()`
scores the real-time alerts on these spikes: caught means a watch or alert
from four weeks before the start to four weeks after. On the data of 26
December 2026, for the 170 spikes outside the 9 known crises:

| Period | Spikes | Caught at watch | Caught at alert |
|---|---|---|---|
| 2008-2018 | 80 | 56% | 21% |
| 2019 to the freeze | 90 | 31% | 9% |
| All | 170 | 43% | 15% |

This is the weakest result in the project. The alert level catches 63% of
the documented crises but only 15% of these smaller spikes, and both levels
caught less from 2019 on. About 40% of watch and alert episodes start within
four weeks of such a spike. The thresholds were set to keep false alarms
near one every three years per market, and the frozen rules (below) are not
changed after seeing this; a lower threshold would be a new rule with a new
freeze date. Counting every 30% rise, recoveries included, alert catches 8%.

**Do alerts last?** `mp_alert_record()` checks every alert in the real-time
history 4 weeks later: 93% of 96 spike alerts still had prices at least 15%
above the alert week's normal, though prices had usually eased (median
change -20%). Each Telegram alert quotes this record for its crop.

### Spillovers: who leads whom

`mp_spillovers()` takes every pair of markets trading the same crop and
compares their weekly changes in seasonally adjusted log prices (each
market's own seasonal pattern is removed first, so a shared monsoon peak is
not mistaken for a link). For each pair it reports the cross-correlation by
lag, Granger tests in both directions with Benjamini-Hochberg adjustment,
and the share of a move that passes through within a month. Interpolated
weeks are left out.

A link means that one market's price changes come first and help predict
the other's. It is a statistical finding, not evidence that produce
travels between the two markets: a shared cause, such as rain in both
growing areas, can produce the same pattern.

On 2008-2026 data, most one-way links run from a producing hub to a city.
Two do not: Bangalore leads Azadpur for onion (two cities), and Burdwan
leads Agra for potato (two producing hubs).

| Crop | Leader | Followers (pass-through within a month) |
|---|---|---|
| Onion | Lasalgaon | Bangalore (71%), Azadpur (70%) |
| Onion | Pimpalgaon Baswant | Bangalore (71%), Azadpur (65%) |
| Onion | Bangalore | Azadpur (66%) |
| Tomato | Kolar | Bangalore (108%), Azadpur (56%) |
| Tomato | Madanapalli | Bangalore (85%), Azadpur (37%) |
| Tomato | Pune | Bangalore (70%) |
| Potato | Burdwan | Agra (44%), Azadpur (33%) |
| Potato | Farukhabad | Azadpur (45%) |

Pass-through is a point estimate with no confidence interval yet; a value
above 100% (Kolar to Bangalore) means the follower moves more than the
leader on average, not that more produce arrives. For Lasalgaon to Azadpur
the Granger test gives q < 10^-18 one way and q = 0.68 the other. Lasalgaon and Pimpalgaon, 20 km apart, move together
(same-week correlation 0.79) with no clear leader.

**These links are not permanent.** Fitted separately on 2008-2016 and
2017-2025, only 3 of the 9 one-way links from the first period hold in the
second (Lasalgaon to Bangalore, Kolar to Azadpur, Burdwan to Agra); most of
the rest become two-way. The ripple model re-learns its leader at every
refit, so it follows such changes, but a link in this table is a tendency,
not a rule.

**Which links hold.** `mp_spillover_stability()` refits the tests on
6-year windows starting every 2 years from 2008 (seven windows, the last
one shorter) and counts, for each direction of each pair, the windows in
which it is significant (q < 0.05). A link is called stable when it holds
in at least two-thirds of them; the median pass-through across those
windows comes with its range. On the data of 26 December 2026, 12 of the
44 directed pairs are stable, including 9 of the 13 one-way links in the
table above:

| Crop | Stable link | Windows | Pass-through (range across windows) |
|---|---|---|---|
| Onion | Lasalgaon to Azadpur | all | 73% (58% to 76%) |
| Onion | Lasalgaon to Bangalore | 6 of 7 | 74% (62% to 87%) |
| Onion | Pimpalgaon Baswant to Bangalore | all | 73% (60% to 86%) |
| Onion | Pimpalgaon Baswant to Azadpur | 6 of 7 | 67% (60% to 71%) |
| Onion | Bangalore to Azadpur | 6 of 7 | 68% (62% to 75%) |
| Tomato | Kolar to Bangalore | all | 109% (104% to 111%) |
| Tomato | Madanapalli to Bangalore | all | 90% (80% to 92%) |
| Tomato | Madanapalli to Pune | 5 of 6 | 59% (50% to 59%) |
| Potato | Burdwan to Agra | all | 45% (36% to 58%) |
| Potato | Farukhabad to Agra | all | 66% (45% to 76%) |
| Potato | Farukhabad to Azadpur | 5 of 7 | 50% (22% to 77%) |
| Potato | Azadpur to Agra | all | 65% (34% to 70%) |

Kolar to Azadpur, Madanapalli to Azadpur, Pune to Bangalore and Burdwan to
Azadpur are significant over the full history but not in most windows. The
dashboard's network shows only stable links by default, with a switch for
the full-history view.

`mp_ripple_watch()` combines this with the week's signals: when a leading
market is on watch or alert, the bulletin names the markets that usually
follow and where they stand now.

### Forecasting

Eight models forecast the weekly price 1 to 4 weeks ahead (`?mp_forecast_models`):
"no change", same week last year, seasonal pattern only, two standard
benchmarks (exponential smoothing, ETS, and ARIMA(1,1,0), both fitted with
`stats::arima()` on the seasonally adjusted price), mean reversion toward
the past-year level, *ripple* (mean reversion plus the recent momentum of
the market that has best predicted this one), and *blend*, the average of
"no change" and ripple.

`mp_backtest()` walks forward through history from 2012. Every 26 weeks it
re-estimates seasonal patterns, regression coefficients and which market
leads which, using only data up to that week, then forecasts each following
week from data up to that week. Two tests check this. One corrupts every
weekly price after a cut-off and checks that no earlier forecast changes.
The stricter one (`tests/testthat/test-leakage.R`) deletes the future from
the *daily* data, rebuilds the weekly series, and checks that the forecast
made in the last week before the cut-off is identical. It found two ways
future prices could reach a forecast through gap filling (a leader's
filled week, and filled weeks at the end of a training window) and fails
32 times without the fixes added in 1.2.0. On the real data neither had
fired: 9,024 last-week forecasts at 24 cut-offs were unchanged. The 80% intervals come from
each model's errors on the two years before each refit, forecast out of
sample, because in-sample residuals made them too narrow (70-74% coverage on
simulated data; 76-78% after the change).

**Results.** One week ahead, "no change" is hard to beat: ripple and mean
reversion are 3-5% *worse*. The blend was chosen by comparing models on
2012-2018 and then checked on 2019-2025, which it had not seen:

| Weeks ahead | Blend error | "No change" error | Error reduction | In 80% range |
|---|---|---|---|---|
| 1 | 9.8% | 10.0% | 2% | 79% |
| 2 | 14.9% | 16.0% | 6% | 80% |
| 3 | 18.6% | 21.1% | 10% | 80% |
| 4 | 22.4% | 26.4% | 12% | 80% |

Errors are mean absolute percentage errors over about 2,900 forecasts per
horizon; error reduction is in mean absolute log error. The standard
benchmarks do worse: 4 weeks ahead, ETS and ARIMA both have 24.8% error,
against the blend's 22.4%, and one week ahead both lose to "no change"
(10.9% and 10.8%). The blend also has a lower interval score (a proper score
for the 80% ranges that rewards narrow ranges that hold the outcome) than
"no change" and both benchmarks at every horizon. Picking a model per
market on 2012-2018 did no better on 2019-2025 (it chose the blend for 10 of
13 markets), so one model is used everywhere. Gains are largest for tomato.

**Is the gain real?** `mp_accuracy_breakdown()` splits the results by crop
and season and tests each with a Diebold-Mariano test (errors in the same
week averaged first, because markets move together):

| Group | 1 week ahead | 4 weeks ahead |
|---|---|---|
| All | +2% (p 0.11) | +12% (p < 0.001) |
| Onion | +1% (p 0.62) | +9% (p 0.001) |
| Potato | +1% (p 0.76) | +12% (p < 0.001) |
| Tomato | +2% (p 0.45) | +14% (p < 0.001) |
| December to May | +3% (p 0.01) | +15% (p < 0.001) |
| June to November | +1% (p 0.98) | +10% (p 0.002) |

Four weeks ahead the gain holds for every crop and both halves of the year.
One week ahead it is small and not significant overall or for any single
crop, so the 1-week forecast is, in effect, "no change": the blend's value
is at 2 to 4 weeks.

**Ranges and years.** `mp_gain_check()` adds three checks on the same
forecasts: a 90% range for the gain from a moving-block bootstrap (8-week
blocks of forecast weeks, so weeks that share errors are resampled
together), the Diebold-Mariano test with the Harvey-Leybourne-Newbold
small-sample correction, and the gain year by year. Four weeks ahead the
gain is 12% (9% to 15%), and the corrected p-value is still below 0.001.
One week ahead it is 2% (0% to 3%), p 0.11. Year by year:

| Year | 1 week ahead | 4 weeks ahead |
|---|---|---|
| 2019 | -6% (p 0.01) | -1% (p 0.83) |
| 2020 | +6% (p 0.01) | +15% (p < 0.001) |
| 2021 | +6% (p 0.02) | +15% (p < 0.01) |
| 2022 | +5% (p 0.01) | +15% (p < 0.001) |
| 2023 | +5% (p 0.28) | +20% (p < 0.001) |
| 2024 | +2% (p 0.56) | +14% (p < 0.01) |
| 2025 | +1% (p 0.49) | +7% (p 0.17) |
| 2026 | -6% (p 0.05) | +9% (p 0.14) |

The 4-week gain is significant in 5 of the 8 years, 2020 to 2024. It is
absent in 2019 and smaller and not significant in 2025 and 2026, and one
week ahead the blend was worse than "no change" in 2019 and 2026. The 12%
average leans on the middle years; whether it holds now is what the frozen
live record will show.

**Patchy data.** `mp_accuracy_by_reporting()` splits the same forecasts by
how many of the 13 weeks up to the forecast had a real price. With all 13,
the 4-week error is 22.1% against 26.2% for "no change" (a 13% gain); with
9 to 12, it is 24.4% against 27.9% (9%). Fewer than 20 backtest forecasts
had less data than that, too few to judge, because the backtest only
scores weeks where every model could forecast.

**The 80% ranges are too narrow in a crisis.** In ordinary weeks the
blend's 80% ranges held the outcome about 80% of the time on 2019-2026
data. In weeks inside the known crises they held it only 56% to 61% of the
time, depending on the horizon (about 220 forecasts per horizon). Read the
ranges as typical uncertainty, not as crisis-proof.

**Why the forecast moved.** Each blend forecast is split into the parts
that make it: the usual seasonal change, the pull back toward the market's
normal, its own recent trend, the leading market's recent move and an
average drift. The parts add up exactly to the change from the latest
price, and the largest ones are written out in the dashboard and the API,
for example "Down 7%: Pimpalgaon Baswant's recent move -9%, its own recent
trend +4%, usual seasonal change -2%" (Azadpur onion, 4 weeks ahead, on the
data of 26 December 2026).

The model needs 13 reported weeks in the past year. Until the live feed has
that many after the gap since CEDA's last update, forecasts fall back to the
seasonal pattern alone and the bulletin says so.

### Arrivals as an early warning

Fewer tonnes reaching a market should push its price up. `mp_arrival_check()`
tests this on the full CEDA history of the panel: after an arrival
shortfall begins, does a price spike follow within 8 weeks more often than
in any week?

| Crop | Shortfalls | Spike within 8 weeks | Any week | Lift | Median lead |
|---|---|---|---|---|---|
| Onion | 131 | 18% | 11% | 1.7x | 4 weeks |
| Tomato | 80 | 30% | 21% | 1.4x | 2 weeks |
| Potato | 67 | 24% | 10% | 2.4x | 3 weeks |
| All | 278 | 23% | 14% | 1.6x | 4 weeks |

Both series are scored in real time (see *Shock detection*). A shortfall is
a useful extra warning, strongest for potato, but most shortfalls are not
followed by a spike. data.gov.in does not publish
arrivals, so live use needs CEDA's archive to be current.

### Rain at the producing hubs

Heavy rain at harvest and a weak monsoon have both come before past price
spikes (the Economic Survey 2021-22 links the late-2020 onion spike to
heavy September rain in Karnataka and Maharashtra). The `rain-update`
workflow fetches daily rainfall and daily highs at the eight producing hubs
of the panel (`inst/extdata/rain_points.csv`) from NASA POWER, which is
free and needs no key, every Sunday night, and stores weekly totals, the
mean daily high and the number of days at 40°C or more in
`data/rain/weekly.csv`. `mp_rain_anomaly()` compares each hub's last four
weeks with the same weeks of 1991-2020, using only years before the week
in question; the bulletin lists each hub's rain against normal and marks
unusually wet or dry spells. `mp_heat_anomaly()` does the same for the
mean daily high over the last four weeks, in degrees above or below
normal, and marks a spell unusually hot when it is warmer than 90% of
earlier years and at least 2°C above normal. All of this is context next
to the price signals, not an alert.

Rain does not enter the forecasts. `mp_rain_experiment()` tests whether it
should: it fits a rain correction to the blend's errors on origins up to
2018 (rain anomalies over the last 4 and 12 weeks, ending the week before
the origin; a city market uses the mean over its crop's producing hubs)
and scores it on 2019 onwards against the plain blend, with a
Diebold-Mariano test. Since the weekly file has daily highs (1.7.0), the
4-week heat anomaly is added as a third term (`coef_heat`). The result is
written to `data/analysis/rain_experiment.csv`. On rain alone it showed no
gain: errors changed by 1% or less either way for every crop and horizon.
With heat added it is worse: onion forecasts lose 2% to 5% (p < 0.01 at
every horizon), potato gains under 1%, and tomato loses about 1%. So
neither rain nor heat is used in the forecasts.

**Rain at one hub, prices elsewhere.** `mp_rain_transmission()` asks a
narrower question: does rain at a producing hub show up later in the
prices of other markets of the same crop? For each hub and market it
regresses the market's seasonally adjusted price change over the next 2,
4, 6, 8, 12 and 16 weeks on the hub's 4-week rain anomaly, with
Newey-West standard errors (the changes overlap) and Benjamini-Hochberg
adjustment over all tests. Of 210 tests on 2008-2026 data, 3 hold at
q < 0.1, all for one pair: rain twice the normal at Burdwan goes with
potato prices at Farukhabad 5.2% higher four weeks later (2.5% to 8.0%,
q 0.037), with smaller effects at two and six weeks. Every other hub and
market shows nothing clear. The bulletin reports the count and the
clearest link; it is a past association, not a forecast.

A point near a market town stands for its growing area only roughly, and
city markets such as Azadpur draw from several states, so only producing
hubs have their own rainfall.

### Government measures

Export bans, export duties, minimum export prices, stock limits and
subsidised sales have moved these prices more than once.
`inst/extdata/policy_events.csv` lists 13 such measures since 2019, each
with its date and a link to its source (mostly Press Information Bureau
releases), and `mp_policy_events()` reads it. The market explorer marks
the ones inside its window with a dotted line and a short label. Only
measures with an official or clearly reported date are listed; the list
is added to by hand.

### All India

The panel is the core; around it, `mp_india_daily()` turns every saved
record into one series per market and crop: more than 1,000 markets
reported in the daily feed's first four days.
When a market was renamed at the portal move ("Pimpalgaon" to "APMC
Pimpalgaon Baswant"), the two names are joined only if they are in the same
district, one contains the other, the old one stopped at most 8 weeks
before the new one started, and there is exactly one such candidate.
Each series gets the same shock detection as the panel, with two years of
history as the minimum (the panel uses three). The bulletin, dashboard and
API summarise the results by state.

Small markets often enter last week's price again when nothing new was
recorded: one potato market showed exactly Rs 200 per quintal (Rs 2 per
kg) for weeks. In the all-India screen, a week that repeats the last
reported price, once that price has been reported three times in a row, is
marked `repeated` (`mp_weekly_series(..., max_repeat = 3)`). It stays in the
history, so the seasonal norm still has an unbroken series (and is still
fitted on it), but it does not count as a current reading, nor as one of
the prices a credible norm must fall within. On the
data of 24 December 2026 this marked 8.6% of reported market-weeks and
took the markets flagged this week from 178 to 161: 21 flags dropped, all
markets whose latest "price" only repeated earlier weeks, and 4 new ones,
markets whose last real price is far from normal. Marked weeks are listed
in `data_quality.csv` (rule `repeated_price`). The 13 panel markets are not
filtered: they rarely repeat a price (5 runs of six weeks or more in 20
years), and their forecasts and scores stay as published.

**Short histories.** The data.gov.in history starts in January 2022, so most
markets outside the panel have too little of it for their own seasonal
pattern: on the data of 25 December 2026, half of the 9,029 market and crop
pairs had fewer than 52 reported weeks, and 1,476 of the 2,955 listed
markets had no signal at all. `mp_pooled_profiles()` gives such a market a
borrowed pattern: the week-by-week median of the patterns of markets of the
same crop in the same state with at least three years of reports (or of
the crop nationally, where a state has fewer than three). The market keeps
its own level, and its spread is never narrower than the typical spread of
the markets it borrows from, because a spread fitted on a year of data is
too narrow. Its readings are marked `norm_source = "pooled"`, always have
low confidence, and are never sent as Telegram alerts.

**Data-quality grades.** `mp_quality_score()` grades every market on its
last 52 weeks: the share of weeks with a real price, times one minus the
share of repeated prices, times one minus the share of impossible prices,
as a score out of 100. A is 80 or more, B is 50 to 79, C is below 50. The
dashboard's All India table shows the grade, and the API gives the grade
and score. On the data of 26 December 2026, 1,278 markets are graded A,
941 B and 742 C. A grade describes how complete and clean the feed is,
not whether the price is right.

**Map.** The dashboard's All India page draws every market with a current
reading on a map, coloured by how far its price is from normal, with a
ring around alerts. Markets are placed at their district, so markets in
one district share a dot.

Checked on 244 markets with three years or more, each cut to its last 80
weeks and given a pattern borrowed from the other markets:

| Norm for the cut series | Signal matches the full history | Flags the full history also raises | Normal weeks wrongly flagged | Weeks on alert |
|---|---|---|---|---|
| Borrowed pattern and spread floor (used) | 83% | 48% | 6.9% | 1.9% |
| Borrowed pattern, own spread | 73% | 61% | 19.1% | 9.8% |
| No seasonal pattern | 68% | 28% | 21.3% | 9.0% |

The full history put 5.1% of these weeks on alert, so the borrowed norm is
cautious: it misses about half the flags but rarely raises a false one.
With it, 2,289 of the 2,955 markets have a signal (830 on a borrowed norm,
12 of those on alert). Markets with their own pattern are unchanged.

### What MandiPulse does not cover

MandiPulse forecasts the modal **wholesale** price at a named mandi. A
farmer's realised price is lower: transport, commission, market fees,
grading and weight loss come off it, and differ by state, crop and season.
An RBI working paper puts the farmers' share of the consumer rupee at about
33% for tomato, 36% for onion and 37% for potato (Roy et al., RBI Working
Paper 08/2024); MandiPulse has no data to estimate the share of the
wholesale price. It can show the direction and timing of wholesale moves,
not what a farmer will net or whether holding stock pays.

**Which markets.** MandiPulse sees only markets that report to Agmarknet,
and how many report changes from week to week. `mp_reporting_coverage()`
counts, for each crop and state, the markets with a fresh price in the
last four weeks against the usual count over the past year, and the
bulletin lists states far below usual. On the data of 26 December 2026,
976 onion, 891 potato and 1,010 tomato markets reported, against a usual
995, 889 and 1,020. No Kerala market has appeared in the data.gov.in feed
since the week of 18 May 2026, against about 60 per crop before. Markets
that never report to Agmarknet are not counted anywhere, so these numbers
cannot show how much of India's trade MandiPulse misses.

**Two history sources.** A panel market's history comes from CEDA up to
October 2025 and from data.gov.in after it. `mp_source_check()` builds a
weekly series from each source alone and compares them where both have the
same market and week: 2,256 weeks in 2022 to 2025. They are within 5% of
each other in 99% of those weeks (the median gap is zero) and their 4-week
changes correlate at 0.999, which is expected, as both come from Agmarknet.
The switch of source is not a break in the series.

**What an alert means.** A watch or alert is a statistical warning: the
price is far from its usual level for this time of year. It is not a
confirmed shortage or crisis. This sentence (`mp_alert_meaning()`) is shown
in every Telegram message, on the dashboard, in the bulletin and in the
API's `/alerts`.

### Frozen rules

Every number above was produced after looking at the same history, and
each release has looked at 2019 onwards again, so the 2019 test period is
no longer unseen. On 27 December 2026 (version 1.8.0) the rules were frozen
in `inst/extdata/frozen_rules.csv`: the watch and alert thresholds, the
15% minimum distance, the seasonal norm's settings, the blend model, the
horizons, the refit interval and the 80% ranges. A test fails if any
package default drifts from that file or the weekly pipeline overrides one,
so a change to a rule has to come with a new freeze date. Everything
published after the freeze is scored apart from what came before:
`mp_since_freeze()` for the live forecasts, by the date each was
published, and the "after freeze" rows of `mp_objective_check()` for spikes.
The dashboard's Accuracy page and the bulletin show both. Until a few
hundred forecasts are scored, they say little.

### Live record

A backtest can always be rerun with hindsight; a record written at the
time cannot. Each weekly run appends that week's forecasts and alerts to
`data/log/forecasts.csv` and `data/log/alerts.csv` (`mp_log_week()`). Rows
are only ever added: a forecast already logged is never written again or
changed, and git history shows every addition. `mp_score_log()` scores each
logged forecast once its target week has a real price, against "no change",
and the bulletin's *Live record* section shows the result. The log started
in December 2026, so it will take months to say much.

### Running and reproducing

**Health check.** Every evening the `health` workflow checks that the daily
fetch, the history backfill, the weekly analysis and the live log are
fresh, and that the bulletin answers (the dashboard only on Mondays,
because opening it uses free-plan hours). It saves the result to
`data/health/` and, if anything fails, opens a GitHub issue labelled
`health` (or comments on the open one), which GitHub emails to the owner.
The bulletin shows the latest result. `mp_health_check()` does the checks.

**Reproduction.** Every month the `reproduce` workflow checks out the
commit that last wrote `data/analysis/forecast_accuracy.csv`, rebuilds the
backtest accuracy and the crisis check on a fresh machine with
`scripts/reproduce.R`, and fails if any number differs by more than
rounding. A first run on commit `f2f78e1` (25 December 2026), on a
different machine from the one that made the numbers, matched all 190
values. Anyone can do the same with no API key:

```sh
git clone https://github.com/404rush/mandipulse && cd mandipulse
R -e 'install.packages(c("remotes", "nanoparquet")); remotes::install_local()'
Rscript scripts/reproduce.R
```

### Alerts on Telegram

After each weekly run, `scripts/notify_telegram.R` sends a message for every
market that went on alert that week (on alert now, not the week before, by
the log). Each one says which market, how far from normal and how
confident, why where the data shows it (arrivals below normal, a leading
market already moving), how often past alerts for that crop held, how
many markets across India are on alert, and that an alert is a
statistical warning, not a confirmed shortage. Nothing is sent in a quiet week.
See *Setup* to turn it on.

The sender is built for the ways a bot can fail:

| Case | What happens |
|---|---|
| Run twice in a week, or rerun after a failure | Each sent alert is recorded in `data/log/sent.csv` and never sent again |
| Data more than 14 days old | Nothing is sent, and the run shows a warning |
| Log or sent list cannot be read | Nothing is sent, so old alerts are not repeated |
| Alert with a missing or broken number | Left out of the message |
| Many alerts at once | The 10 furthest from normal are sent, with a count of the rest and a note to check the data first if half the markets alert |
| Message over Telegram's 4,096-character limit | Split into parts of at most 3,500 characters |
| Telegram's rate limits (1 message a second per chat, 20 a minute per group) | Messages are spaced 1.1 seconds apart, or 3.1 seconds for groups and channels; a "too many requests" reply is retried after the wait Telegram asks for (at most a minute) |
| Telegram or the network briefly down | Up to 4 tries, waiting longer each time; 30-second timeout |
| Telegram cannot read the formatting | The message is sent again as plain text |
| Group upgraded to a supergroup | Sent to the new chat, with a warning to update `TELEGRAM_CHAT_ID` |
| Wrong token, bot blocked or removed, or a malformed secret | Stops after the first failure instead of failing every message |
| Secret pasted with spaces or a line break | Trimmed |

Names from the data are escaped, errors never show the bot token, and a
failed send never stops the bulletin. The step runs before the weekly
commit, so the sent list is saved with that week's tables; if any message
fails, the step is marked failed in the Actions log.

## Dashboard and API

![The market explorer: Lasalgaon onion against its normal range, with forecasts](man/figures/dashboard-explorer.png)

The **dashboard** (`mp_app()`, built with Shiny and bslib) is live at
<https://404rush.shinyapps.io/mandipulse/> and has seven pages:
this week's signals by crop, with ripple watch and a diagram of which
markets lead which (stable links only, unless switched to the full
history); a market explorer with forecasts, why each forecast moved, and
government measures marked on the chart; all of India by state and market,
with a data-quality grade per market and a map; all forecasts; accuracy;
net price at nearby mandis; and method and credits.

**Accuracy.** How often the 80% ranges held the outcome on 2019 onwards, by
crop and horizon, in ordinary weeks and in documented crisis weeks, with
the misses split into below and above the range (`mp_calibration()`). In
ordinary weeks the ranges hold 80% of outcomes, as they should; in crisis
weeks 56% to 61%, and most misses there are above the range. The page also
lists accuracy by market, and every forecast in the live log with what
happened (`mp_forecast_record()`): the actual price, the error, whether the
range held it, and the error of "no change".

**Net price.** A seller picks the nearest mandi and enters their own costs:
transport per quintal per 100 km, commission, market fees and weight lost
on the way. Every cost starts at zero, because MandiPulse does not know
them. For each mandi with a report in the last two weeks within the chosen
distance, the page shows the latest price, the costs and what the seller
would keep (`mp_net_prices()`):

```
kept = price x (1 - loss) x (1 - commission - fees) - transport x km / 100
```

For the 13 panel mandis it also shows the forecast range 2 to 4 weeks ahead,
net of the same costs. Each all-India market is placed at a point inside
its district, from 2011 Census district boundaries (`mp_locate_markets()`;
districts created or renamed since 2011 map to the district they came
from, in `inst/extdata/district_aliases.csv`); on the data of 25 December
2026 all 2,961 listed markets were placed. Distances are straight lines
between those points, so road distances are longer. Modal prices mix
grades, so a higher price elsewhere may be for better produce.

The **API** (`mp_api()`, built with plumber) serves the same results as
JSON, with interactive documentation at `/__docs__/`:

| Endpoint | Returns |
|---|---|
| `GET /health` | Status, latest data week, data source, any tables that failed to load |
| `GET /markets` | The markets tracked, with location and latest signal |
| `GET /latest?commodity=onion` | Latest price per market against its seasonal norm |
| `GET /alerts` | Markets on watch or alert, markets likely to follow, and what an alert means |
| `GET /forecast?market=tomato_azadpur` | Forecasts 1 to 4 weeks ahead with 80% ranges, and why each moved |
| `GET /series?market=onion_lasalgaon&weeks=52` | Recent weekly prices, norm and signals |
| `GET /leaders?commodity=tomato` | Which markets lead which |
| `GET /india?commodity=onion&state=Maharashtra&signal=flagged` | Every market in India with a current reading (`signal`: alert, watch, normal or flagged), its data-quality grade and location |
| `GET /india/states?commodity=onion` | Alerts and watches per state |
| `GET /record?market=onion_azadpur` | Every published forecast, and how it turned out |
| `GET /calibration?commodity=tomato` | Backtest error and 80%-range coverage, in ordinary and crisis weeks (`commodity=all` for all crops together) |

```sh
curl "http://localhost:8000/forecast?market=tomato_azadpur"
# [{"market":"tomato_azadpur","weeks_ahead":1,"target_week":"2026-12-21",
#   "forecast_rs_kg":19.5,"low_rs_kg":14.29,"high_rs_kg":22.63, ...}, ...]
```

Unknown markets or commodities get a 404 with a message; bad parameters
get a 400.

Both read the weekly analysis tables from the `MANDIPULSE_DATA` setting.
By default that is this repository on GitHub, so a deployed copy shows each
Monday's results without being redeployed. Set it to a local `data` folder
to work offline. Tables are cached for an hour.

### Running them

With Docker (the image is built, smoke-tested and published by the
`docker` workflow on every push):

```sh
docker run -p 3838:3838 ghcr.io/404rush/mandipulse        # dashboard: http://localhost:3838
# pin a release instead of the latest build: ghcr.io/404rush/mandipulse:1.8.0
docker run -p 8000:8000 ghcr.io/404rush/mandipulse api    # API: http://localhost:8000/__docs__/
docker compose up                                         # both
```

From R:

```r
mandipulse::mp_run_app()                       # dashboard
plumber::pr_run(mandipulse::mp_api(), port = 8000)  # API
```

The live dashboard is hosted on shinyapps.io (free tier). To host your own, add `SHINYAPPS_ACCOUNT`,
`SHINYAPPS_TOKEN` and `SHINYAPPS_SECRET` as repository secrets and run
**Actions > deploy-dashboard**. It reads data from this repository, so it
only needs redeploying when the code changes. The image also runs on any host that runs
containers and sets `PORT`.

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
5. **History for every market.** Run **Actions > ogd-backfill > Run
   workflow** with a budget of 300 minutes. It fetches about three years
   for all three crops from data.gov.in with the same key; if it stops
   early (time limit or rate limit), run it again and it carries on. After
   that it runs every day by itself and fetches the last 14 days again,
   because mandis report late.
6. **Docker image (automatic).** The `docker` workflow publishes
   `ghcr.io/404rush/mandipulse` on each push to main, tagged `latest`, the
   package version (for example `1.3.0`) and the commit. To let others pull it,
   open the package under your GitHub profile's **Packages** tab and set its
   visibility to public.
7. **Hosted dashboard (optional).** See *Running them* above.
8. **Telegram alerts (optional).** In Telegram, message **@BotFather**,
   send `/newbot` and follow the steps; it gives you a bot token. Start a
   chat with your new bot (or add it to a group or channel), send it any
   message, then open `https://api.telegram.org/bot<token>/getUpdates` in a
   browser and copy the `chat` `id` from the reply. Add both as repository
   secrets, `TELEGRAM_BOT_TOKEN` and `TELEGRAM_CHAT_ID`. Until they are set,
   the weekly run only prints what it would send. To check the secrets,
   open **Actions > telegram-test > Run workflow**: a green run and a test
   message in your chat mean both are right, and a red run says which one
   is wrong. A group or channel ID
   starts with `-`; a public channel can also be given as `@name`. If the
   bot is in a group that later becomes a supergroup, the Actions log shows
   the new ID to put in the secret.
9. **Rain, health and reproduction (automatic, no keys).** `rain-update`
   runs every Sunday night, `health` every evening and `reproduce` every
   month. To start the rain record straight away, run **Actions >
   rain-update > Run workflow** once.

Locally, copy `.Renviron.example` to `.Renviron`, fill in the keys and
restart R:

```sh
R -e 'devtools::install()'
R -e 'targets::tar_make()'                                      # daily fetch
Rscript scripts/ceda_backfill.R                                 # CEDA history
OGD_BUDGET_MINUTES=300 Rscript scripts/ogd_backfill.R           # all-market history
R -e 'Sys.setenv(TAR_PROJECT = "weekly"); targets::tar_make()'  # analysis (also appends to data/log/)
Rscript scripts/notify_telegram.R                               # new alerts to Telegram
Rscript scripts/rain_update.R                                   # rainfall at the hubs
Rscript scripts/health_check.R                                  # health check
Rscript scripts/reproduce.R                                     # rebuild headline numbers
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
and its "no data" replies. Shock detection, spillovers and forecasts are
tested on synthetic series where the right answer is known: a planted
two-week lead, a mean-reverting market, a city that copies its hub three
weeks later, and two checks that forecasts never use data from after their
origin, one of them rebuilding everything from daily data with the future
deleted. The permanent log is tested to only ever grow. The Telegram
sender is tested against a mocked Telegram for each case in the table
above, including that its token never appears in an error. NASA POWER is replaced the same way, with a saved response.
The borrowed seasonal norms are tested on synthetic markets whose
pattern is known, the health check on folders with fresh, stale and
missing data, and the rain experiment on a backtest with a planted rain
effect (found) and one without (no gain). Heat anomalies are tested on a
planted hot month, rain transmission on a planted four-week effect at a
distant market, link stability on a lead that holds and one that stops,
and the forecast breakdown by checking that its parts add up to the
forecast. A test checks that the package defaults match the frozen rules.
The fixed-rule spikes are tested on a planted spike and a planted recovery,
the gain check on a planted gain and on none (its range must then cover
zero), the source comparison on two sources that differ in one known week,
and the reporting count on markets that go quiet. The API handlers are tested on trimmed copies of real output
tables, and one test starts the API as a real web server and calls it over
HTTP. The dashboard's server logic is tested with `shiny::testServer()`.

## Repository layout

```
R/                  package functions
  api.R ceda.R ogd.R  data.gov.in, CEDA and history backfill clients
  clean.R validate.R  cleaning and data checks
  panel.R             market panel and name-to-ID matching
  series.R            stitching sources into weekly series
  shocks.R            seasonal norms (own or borrowed), z-scores, signals
  quality.R           data-quality grade per market
  places.R            district locations of markets, distances
  netprice.R          net price at nearby mandis
  accuracy.R          range calibration, the forecast record, accuracy by
                      weeks reported
  freeze.R            the frozen rules, scoring since the freeze
  events.R            spikes found by a fixed rule, and alerts scored on them
  sources.R           CEDA against data.gov.in
  reporting.R         markets reporting against usual
  rain.R              rain and heat at the producing hubs, rain experiment,
                      rain at distant markets
  health.R            health check of data and pages
  spillover.R         who leads whom, which links hold, ripple watch
  forecast.R          forecast models, walk-forward backtest, gain checks
  india.R             every market in India
  validation.R        out-of-sample threshold check, arrivals as a warning
  log.R notify.R      permanent forecast log, alert record, Telegram alerts
  analysis.R plot.R   episodes, outputs, charts, map, government measures
  dashboard_data.R    loading results for the dashboard and API
  app.R web_api.R     Shiny dashboard, plumber API
tests/testthat/     unit tests, fixtures and fake servers
_targets.R          daily pipeline
pipelines/weekly.R  weekly analysis pipeline
scripts/            history downloads, Telegram alerts, rain update,
                    health check, reproduction
reports/            Quarto bulletin
inst/app/www/       dashboard assets
inst/extdata/       market panel, crisis list, rain hubs, district points
                    and aliases, state outlines, government measures,
                    frozen rules
data-raw/           how the district points and state outline files were
                    built
Dockerfile docker/  container image and its entrypoint
data/raw/           daily snapshots, one folder per arrival date
data/history/       CEDA history for the panel
data/ogd/           data.gov.in history for every market, by crop and month
data/manual/        Agmarknet CSV exports (optional)
data/analysis/      weekly output tables
data/log/           permanent log of forecasts and alerts, and the alerts
                    sent to Telegram (append only)
data/rain/          weekly rainfall at the producing hubs
data/health/        latest health check and its history
.github/workflows/  checks, daily fetch, history backfill, CEDA refresh,
                    weekly bulletin and alerts, rain update, health check,
                    reproduction, Telegram test, Docker build and
                    publish, dashboard deploy
NEWS.md             changelog
ROADMAP.md          ideas for later versions
FAQ.md              questions about limits and how far to trust the results
```

## Data and credits

* Agmarknet, Directorate of Marketing and Inspection, Ministry of
  Agriculture and Farmers Welfare, via the
  [Open Government Data Platform India](https://data.gov.in), under the
  Government Open Data License, India.
* "CEDA Agri Market Data (CEDA-AMD)". Centre for Economic Data & Analysis,
  Ashoka University, <https://ceda.ashoka.edu.in/agmarknet>. Free for
  non-commercial use. CEDA does not endorse this project.
* Rainfall: NASA POWER, <https://power.larc.nasa.gov>, from the NASA
  Langley Research Center POWER Project, funded through the NASA Earth
  Science Directorate Applied Science Program.
* District locations:
  [2011 Census district boundaries](https://github.com/datameet/maps) by
  the [DataMeet India community](http://datameet.org/),
  [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). MandiPulse
  stores one point inside each district (`inst/extdata/district_points.csv`,
  built by `data-raw/district_points.R`).
* State outlines for the map: state boundaries by the same
  [DataMeet India community](https://github.com/datameet/maps),
  [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), simplified to
  about 6 km (`inst/extdata/india_outline.csv`, built by
  `data-raw/india_outline.R`). Boundaries are drawn for orientation only.
* Government measures: Press Information Bureau releases and other
  reports, linked one by one in `inst/extdata/policy_events.csv`.

Prices are wholesale, in rupees per quintal (shown per kg in the bulletin);
arrivals are in tonnes.

## Author

Arush Giri ([@404rush](https://github.com/404rush)). Licensed under MIT.

﹏𓊝﹏
