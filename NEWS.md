Changelog: all notable changes to Mandi Pulse, newest first. Dates are IST.
Versions follow the `Version` field in `DESCRIPTION`.

# mandipulse 1.8.0 (27 December 2026)

Harder checks on what MandiPulse claims. The rules are frozen so that later
results are a clean test, the alerts are scored on spikes nobody picked,
and the forecast gain, the data sources and the data's coverage get their
own checks. Some results are worse than the earlier ones, and the README
and the new FAQ report them as they are.

## Changed results

* Alerts on spikes found by a fixed rule (see below): of 170 spikes outside
  the 9 known crises since 2008, the real-time alerts reached watch for
  43% and alert for 15% (31% and 9% from 2019 on), against 82% and 63% for
  the known crises.
* The 4-week forecast gain is 12% with a 90% range of 9% to 15%, still
  significant with a small-sample correction. It is significant in 5 of 8
  years (2020 to 2024); not in 2019, 2025 or 2026. One week ahead, the
  blend was worse than "no change" in 2019 and 2026.
* With daily highs added, the rain experiment shows heat makes onion
  forecasts 2% to 5% worse, so neither rain nor heat is used in the
  forecasts.

## New

* Frozen rules: `inst/extdata/frozen_rules.csv` records the thresholds,
  seasonal-norm settings, forecast model, horizons, refit interval and
  range level as of 27 December 2026; `mp_frozen_rules()` and
  `mp_frozen_on()` read it. A test fails if a package default drifts from
  it or the weekly pipeline overrides one.
* `mp_since_freeze()`, written to `data/analysis/since_freeze.csv`: live
  forecasts published after the freeze, scored against "no change", next
  to the 2019 onwards backtest. Shown on the dashboard's Accuracy page and
  in the bulletin.
* `mp_objective_events()` and `mp_objective_check()`, written to
  `objective_events.csv` and `objective_check.csv`: rises of 30% or more in
  four weeks, and spikes (rises that end 30% or more above the usual price
  for the month in the three years before), scored against the real-time
  alerts by period (2008-2018, 2019 to the freeze, after the freeze), with
  and without the known crises. Shown on the Accuracy page and in the
  bulletin.
* `mp_gain_check()`, written to `forecast_gain.csv`: block-bootstrap ranges
  for the gain over "no change", the Diebold-Mariano test with the
  Harvey-Leybourne-Newbold correction, and the gain by crop and by year.
* `mp_accuracy_by_reporting()`, written to `accuracy_by_reporting.csv`:
  backtest accuracy by how many of the last 13 weeks had a real price.
  With 9 to 12, the 4-week error rises from 22.1% to 24.4%.
* `mp_source_check()`, written to `source_check.csv`: CEDA against
  data.gov.in on the 2,256 market-weeks both cover (2022 to 2025); 99% are
  within 5%.
* `mp_reporting_coverage()`, written to `reporting_coverage.csv`: markets
  with a fresh price in the last four weeks against the usual count, by
  crop and state, with the last report date. The bulletin lists states far
  below usual; no Kerala market has reported since May 2026.
* `mp_alert_meaning()`: "A watch or alert is a statistical warning: the
  price is far from its usual level for this time of year. It is not a
  confirmed shortage or crisis." Shown in every Telegram message, on the
  dashboard, in the bulletin and in `GET /alerts` (`meaning`).
* FAQ.md: answers on forecasting, data, testing and alerts, kept up to date
  with each release.

# mandipulse 1.7.0 (26 December 2026)

Seven additions from the roadmap: a data-quality grade for every market, a
map of India, why each forecast moved, which market links hold over time,
heat at the producing hubs, rain traced to distant markets, and government
measures marked on the charts.

## New

* `mp_quality_score()`: a score out of 100 and a grade (A, B or C) for every
  market, from its last 52 weeks: the share of weeks with a real price,
  less repeated and impossible prices. On the data of 26 December 2026,
  1,278 markets are graded A, 941 B and 742 C. `india_latest.csv` has
  `quality_score` and `quality_grade`; the All India table shows the grade
  in a `Data` column; `GET /india` gives `data_quality` and
  `data_quality_score`, along with `norm_source`, `lat` and `lon`.
* `mp_plot_india()`: every market with a current reading on a map of India,
  coloured by its distance from normal, with rings around alerts. Shown on
  the dashboard's All India page. State outlines from DataMeet (CC BY 4.0),
  simplified to about 6 km (`inst/extdata/india_outline.csv`, built by
  `data-raw/india_outline.R`).
* Why the forecast moved: `mp_forecast_latest()` splits each blend
  forecast into the usual seasonal change, the pull toward normal, the
  market's own trend, the leader's move and an average drift
  (`part_*` columns), which add up exactly to the change from the latest
  price, and writes the largest ones out in `why`. Shown in the market
  explorer and returned by `GET /forecast`.
* `mp_spillover_stability()`, written to
  `data/analysis/spillover_stability.csv`: the spillover tests refitted on
  6-year windows every 2 years since 2008, with the share of windows in
  which each direction holds and its pass-through range. 12 of 44 directed
  pairs hold in at least two-thirds of the windows, including 9 of the 13
  one-way links over the full history. `mp_stable_spillovers()` keeps only
  those; the dashboard's network shows them by default, with a switch for
  the full history.
* Heat at the hubs: the rain update now also fetches the daily high
  (NASA POWER `T2M_MAX`). `data/rain/weekly.csv` gains `tmax_c` (mean daily
  high) and `hot_days` (days at 40°C or more). `mp_heat_anomaly()` compares
  the last four weeks with the same weeks of earlier years and marks
  unusually hot spells; the bulletin's hub table shows the daily high and
  its difference from normal once the data are there, and
  `mp_rain_experiment()` adds heat as a third term (`coef_heat`).
* `mp_rain_transmission()`, written to `data/analysis/rain_transmission.csv`:
  does rain at a hub show up 2 to 16 weeks later in prices at other markets
  of the same crop? Newey-West errors and Benjamini-Hochberg adjustment.
  Of 210 tests on 2008-2026 data, 3 hold at q < 0.1, all for rain at
  Burdwan and potato prices at Farukhabad (+5.2% four weeks after rain
  twice the normal, 2.5% to 8.0%, q 0.037). The bulletin reports the count
  and the clearest link.
* `mp_policy_events()` and `inst/extdata/policy_events.csv`: 13 export
  bans, export duties, minimum export prices, stock limits and subsidised
  sales since 2019, each dated and linked to its source. The market
  explorer marks them on the chart (`mp_plot_shocks(events = )`).

## Fixes

* `mp_rain_weekly()` counts hot days before averaging the daily highs.

# mandipulse 1.6.0 (26 December 2026)

Two new dashboard pages: what a seller would keep at nearby mandis, and how
accurate the forecasts are, down to every published forecast.

## New

* **Net price** page and `mp_net_prices()`: pick the nearest mandi, enter
  your own transport, commission, fees and weight loss (all start at zero),
  and see the latest price and what you would keep at every mandi with a
  report in the last two weeks within a chosen distance. Panel mandis also
  show the forecast range 2 to 4 weeks ahead, net of the same costs.
  `mp_net_costs()` checks the costs; `mp_panel_markets()` matches the 13
  panel series to their all-India rows (all 13 match).
* `mp_locate_markets()`, `mp_district_points()`, `mp_distance_km()`: each
  all-India market placed at a point inside its district, from 2011 Census
  district boundaries (DataMeet, CC BY 4.0). Districts renamed or created
  since 2011 map to the district they came from
  (`inst/extdata/district_aliases.csv`, 125 names). On the data of 25
  December 2026, all 2,961 listed markets were placed. `india_latest.csv`
  now has `lat`, `lon` and `located`.
* **Accuracy** page: range calibration by crop and horizon, in ordinary and
  crisis weeks, with misses below and above the range; accuracy by market;
  and the live record.
* `mp_calibration()`, written to `data/analysis/calibration.csv`. On 2019
  onwards the blend's 80% ranges held 80% of outcomes in ordinary weeks and
  56% to 61% in crisis weeks, where more misses fall above the range than
  below it, by up to three to one at 4 weeks.
* `mp_forecast_record()`, written to `data/analysis/forecast_record.csv`:
  every logged forecast with its actual price, error, whether the range
  held it, and the error of "no change"; status `scored`, `waiting` or
  `no price`. `mp_score_log()` now summarises it.
* API: `GET /record?market=` and `GET /calibration?commodity=`.

## Fixes

* `mp_forecast_record()` marks a target week that passed without a real
  price as `no price` instead of leaving it waiting.

## Credits

* README credits NASA POWER (rainfall, since 1.5.0) and DataMeet (district
  boundaries).

# mandipulse 1.5.0 (26 December 2026)

Fixes for known gaps: most all-India markets had too little history for a
seasonal norm; the published numbers could not be rebuilt with one
command; nothing gave a warning when a workflow or site failed; rainfall
was not used; and MandiPulse never said plainly that it covers wholesale,
not farm-gate, prices.

## Changed results

* All-India screen, data of 25 December 2026: 2,289 of 2,955 listed
  markets have a signal (was 1,476). 830 use a borrowed seasonal norm
  (see below), 12 of them on alert. Every market with its own norm is
  unchanged, and so are the 13 panel markets, their forecasts and every
  score in the README.

## New

* `mp_pooled_profiles()`: a market too short for its own seasonal pattern
  borrows one, the week-by-week median of the patterns of markets of the
  same crop in its state with three years of reports or more (the crop's
  national pattern where a state has fewer than three). Its spread is at
  least the typical spread of those markets. `mp_detect_shocks(profiles =)`
  uses it; readings are marked `norm_source = "pooled"`, always low
  confidence, and never sent to Telegram. Checked on 244 long-history
  markets cut to 80 weeks: the signal matched the full history in 83% of
  weeks (68% with no pattern) and 6.9% of normal weeks were wrongly flagged
  (21%). Not used in real-time scoring, where it would leak hindsight.
* Rainfall at the eight producing hubs from NASA POWER (free, no key):
  `mp_rain_points()`, `mp_power_rain()`, `mp_fetch_rain()`,
  `mp_rain_weekly()`, `mp_rain_anomaly()`, `mp_read_rain()`,
  `mp_rain_watch()`; the `rain-update` workflow (Sundays) writes
  `data/rain/weekly.csv`, and the bulletin has a *Rain at the producing
  hubs* section.
* `mp_rain_experiment()`: does a rain correction improve the blend on
  2019 onwards, fitted on origins to 2018? Written to
  `data/analysis/rain_experiment.csv`. The published forecast does not use
  rain.
* `mp_health_check()` and the daily `health` workflow: data freshness,
  bulletin (daily) and dashboard (Mondays, to save free-plan hours). Saves
  `data/health/` and opens or updates a GitHub issue labelled `health` on
  failure. The bulletin shows the latest result.
* `scripts/reproduce.R` and the monthly `reproduce` workflow: rebuild the
  backtest accuracy and crisis check from the commit that made them, on a
  fresh machine, and fail on any difference beyond rounding. A first run
  on commit `f2f78e1` matched all 190 values.

## Text

* README, bulletin and dashboard say that prices are wholesale modal
  prices, not what a farmer receives (*What MandiPulse does not cover*).
* The one-week forecast is described as, in effect, "no change", as the
  backtest shows.
* The dashboard's all-India table has a *Norm* column (own or borrowed),
  and the bulletin counts borrowed norms per crop.

## Fixes

* `mp_detect_shocks()`: a series shorter than a year no longer gives a
  vector-length warning (reachable only with a borrowed pattern).

## Tests

* Borrowed norms on synthetic markets with a known pattern (state and
  national fallback, unchanged own norms, the spread floor, real-time mode,
  Telegram), the health check (fresh, stale and missing data, a page that
  does not answer), and rain (a saved NASA POWER response, the request,
  weekly totals, no look-ahead in anomalies, a planted rain effect found
  and none found in noise).

# mandipulse 1.4.0 (25 December 2026)

Data quality and a bug audit before a wider launch. Small markets often
enter last week's price again when nothing new was recorded; one potato
market showed exactly Rs 200 per quintal for weeks. An audit of the whole
package then found eight more defects, fixed here.

## Changed results

* All-India screen, data of 24 December 2026: 2,947 markets listed (was
  3,126), 161 flagged this week (was 178), 59 on alert (was 68). The 21
  flags dropped are all markets whose latest "price" only repeated earlier
  weeks; 4 flags are new, markets whose last real price (one or two weeks
  old) is far from normal.
  The 13 panel markets, their forecasts and every score in the README are
  unchanged.

## New

* `mp_weekly_series(max_repeat =)`: a week that repeats the last reported
  price, once that price has been reported `max_repeat` times in a row, is
  marked in a new `repeated` column. Weeks with no report do not break the
  run. The week stays in the series, so the history stays unbroken. Off by
  default; the all-India screen uses 3 (8.6% of its reported market-weeks).
* `mp_india_latest()` ignores repeated weeks as current readings, and
  leaves them out of the check that a market's norm falls within the
  prices it has really reported. The seasonal norm itself is still fitted
  on them, so the history stays unbroken.
* `mp_data_quality()` and `data/analysis/data_quality.csv`: every market
  with records or weeks left out in the last year, by rule
  (`impossible_price`, `repeated_price`), with counts, dates and the typical
  dropped price (planned in 1.3.0).
* The bulletin's All India section says how many markets were left out and
  links to the list.
* `mp_drop_invalid()` (see Fixes).

## Fixes

* **One bad record no longer loses a day of data.** A record with no
  market, state or date, or one dated after tomorrow, stopped the daily
  run, so none of that day's records were saved, and the API only serves
  recent days. Such records are now counted (`no_missing_keys`,
  `no_future_dates`, now warnings) and dropped by `mp_drop_invalid()`.
* **The checks log of a failed daily run is now committed**, as the
  pipeline intended (the commit step runs `if: always()`).
* **Scheduled data runs could cancel each other.** GitHub keeps one pending
  run per concurrency group, and all four data workflows shared one, so a
  newly queued workflow could silently cancel another's pending run. Each
  workflow now has its own group (they write different folders), and every
  push retries up to five times with a rebase.
* **API: `/india?signal=flagged` (and `watch`, `alert`) listed signals up to
  four weeks old,** 137 markets against 117 on the dashboard. It now
  returns only current readings (the last two weeks), as the dashboard and
  bulletin do, and every row has `weeks_since_data`.
* **Bulletin: market, district and state names from the data source are
  escaped** before they go into the page, so a name can never add HTML,
  links or scripts.
* Telegram plain-text fallback now decodes `&quot;` and `&#39;`.
* Dashboard All India note said "in the last four weeks" for a filter that
  keeps five; it now says five, and "a new price".

## Tests

* About 710 checks (was 675). New: repeated prices (runs, gaps that do not break
  a run, invalid `max_repeat`, unbroken history), repeated weeks not counted
  as current, the data-quality table, the stale-signal API filter, dropping
  records with missing keys or future dates.

# mandipulse 1.3.0 (25 December 2026)

Launch polish. A walk through everything a visitor sees found impossible
prices shown as alerts, old readings listed as current, missing legend
keys and drifted figures. This release fixes them and updates every
result to a fresh run on the live data.

## Changed results

* Impossible prices are now dropped before any analysis (below). With them
  gone and the newer data:
  * Forecast error, blend: 9.8%, 14.9%, 18.6% and 22.4% for 1 to 4 weeks
    ahead (was 10.0%, 15.2%, 19.1% and 23.1%); "no change": 10.0%, 16.0%,
    21.1% and 26.4%. Error reduction unchanged at 2%, 6%, 10% and 12%.
  * **The 1-week gain is no longer significant overall** (p = 0.11, was
    0.03), nor for any single crop. The README now says plainly that the
    1-week forecast is, in effect, "no change".
  * Alerts: 63% of crisis cases caught, a median 2.4 weeks after the start
    (was 2.6), 0.36 false alarms per market per year (was 0.37). Arrivals
    lift 1.6x (was 1.7x).
* New finding in the README: the 80% forecast ranges hold the outcome about
  80% of the time in ordinary weeks but only 56% to 61% in weeks inside
  known crises.
* The spillover table in the README was out of date: two one-way links no
  longer run from a producing hub to a city (Bangalore leads Azadpur for
  onion; Burdwan leads Agra for potato). The table is updated and now says
  that a link is a statistical finding, not evidence of shipments.

## Data

* `mp_combine_prices()` drops records whose modal price is more than 10
  times above or below the national median for that crop on that day
  (argument `implausible`; `NULL` keeps all). About 0.3% of records are
  dropped, for example Patti APMC and Rania APMC, which report Rs 0.01 per
  quintal. The dropped records are returned as an attribute.
* `mp_seasonal_profile()` caps the long-run drift at a factor of 1.2 a year
  (argument `max_drift`). Short all-India histories gave some markets a
  "normal" below any price they had ever had (Morena potato: Rs 1.5 per kg).
  The panel markets drift 3% to 15% a year and are not affected.
* All-India market and district names lose stray spaces
  ("Pattukottai (Uzhavar Sandhai)", not "Pattukottai(Uzhavar Sandhai )").

## Dashboard

* The All India list shows a market as on watch or alert only if it
  reported in the last two weeks, as the state table and bulletin already
  did.
* Alert and ripple sentences no longer have stray spaces before commas and
  full stops, and read as sentences: "Azadpur potato: price far above
  normal. Rs 9.6/kg against a normal Rs 5.8 (+67%), first week, high
  confidence."
* Legend keys for Watch, Alert and No current reading are drawn even when
  no market is in that state (ggplot2 3.5 dropped them).
* On a phone, the "who leads whom" diagram puts its legend underneath, so
  market names are no longer cut off.
* Links to the bulletin and the Telegram channel in the navigation bar and
  the About page.

## Bulletin

* Links to the Telegram channel and the dashboard at the top.
* Arrivals more than 8 weeks older than the latest prices are no longer
  shown as current signals (CEDA's archive ends in October 2025).
* The validation paragraphs have their own heading, "How well it works",
  instead of sitting under "Live record"; sources have their own heading.
* "1 of 5 readings is low confidence", not "are".

## Docker

* Images are also tagged with the package version (for example `1.3.0`),
  so a release can be pinned.

# mandipulse 1.2.1 (24 December 2026)

Telegram alerts hardened. 1.2.0 sent every message at once, had only been
tried against a mocked Telegram, and could send the same alert twice.

## New

* `mp_send_alerts()` sends a list of messages and returns what was sent:
  * Spaces messages 1.1 seconds apart (3.1 seconds for groups and
    channels) to stay inside Telegram's limits.
  * Sends a message again as plain text if Telegram cannot read its
    formatting.
  * Follows a group that was upgraded to a supergroup, and warns you to
    update `TELEGRAM_CHAT_ID`.
  * Stops after the first failure caused by a wrong token, a blocked or
    removed bot, or a malformed secret, instead of failing every message.
* A `telegram-test` workflow, run by hand, checks both Telegram secrets
  and sends one test message. If a secret is wrong, it says which one and
  why.
* `mp_record_sent()` and `mp_read_sent()` keep `data/log/sent.csv`, the
  alerts already sent. `mp_new_alerts()` skips them, so a rerun never sends
  an alert twice.

## Changed

* `mp_send_telegram()`:
  * Trims spaces and line breaks from the secrets and checks their format
    before sending.
  * Retries a "too many requests" reply after the wait Telegram asks for
    (at most a minute), and retries server and network errors up to 4
    times; 30-second timeout.
  * Raises a classed `mp_telegram_error` with the Telegram error code. The
    token is never in the error.
* `mp_new_alerts()` sends nothing when the newest data is more than 14 days
  old, and leaves out alerts with a missing or broken number.
* `mp_alert_messages()`:
  * Sends at most 10 alerts (the furthest from normal) and counts the rest.
  * Warns that the data may be at fault when half the markets alert at once.
  * Keeps each message under 3,500 characters, even with one very long block.
  * Names a market by its ID when it is not in the panel.
* `scripts/notify_telegram.R` sends nothing if the log or sent list cannot
  be read, records what was sent, and marks the step failed if any message
  failed.
* The weekly workflow sends alerts before it commits, so the sent list is
  saved with that week's tables.

# mandipulse 1.2.0 (24 December 2026)

Honest scoring. Did the published results use hindsight? Testing showed
that the forecasts did not, but the historical alert scores did; this
release fixes that and adds a permanent record.

## Changed results

* Historical alerts are now scored in real time. `mp_detect_shocks()` has a
  new `realtime` option: each calendar year is judged with a seasonal
  pattern, drift and spread fitted only on the years before it, and
  gap-filled weeks are not scored. The calibration, leave-one-crisis-out
  check, track record and arrivals check all use it.
  * Alert level (z >= 2.25): 63% of crisis cases caught (was 59%), with
    about twice the false alarms (0.37 per market per year, was 0.19).
    At least 32% of alarm episodes start inside a known crisis (was 45%).
  * Watch level: 82% caught (unchanged), 1.04 false alarms per market per
    year (was 0.90).
  * Leave one crisis out: z = 2.25 is still chosen all nine times; 24 of 38
    held-out cases caught.
  * Arrivals: a shortfall makes a price spike within 8 weeks 1.7 times as
    likely (was 1.5), with a median lead of 4 weeks (was 3).
* Forecast figures moved slightly after the leakage fixes below: blend
  error 10.0%, 15.2%, 19.1% and 23.1% for 1 to 4 weeks ahead (was 10.1%,
  15.3%, 19.3% and 23.3%).

## New

* `mp_accuracy_breakdown()`: forecast gains by crop and season, each with a
  Diebold-Mariano test. From 2 weeks ahead the gain is significant for
  every crop and both halves of the year; 1 week ahead it is about 2% and
  not significant for any single crop. Written to
  `data/analysis/forecast_breakdown.csv` and shown in the bulletin.
* Permanent log: `mp_log_week()` appends each week's forecasts and alerts
  to `data/log/forecasts.csv` and `data/log/alerts.csv`. Rows are only ever
  added; logging the same week twice changes nothing. `mp_score_log()`
  scores logged forecasts once their week arrives
  (`data/analysis/live_accuracy.csv`, the bulletin's *Live record*).
* `mp_alert_record()`: how often past alerts held 4 weeks later
  (`data/analysis/alert_record.csv`). 92% of 93 spike alerts still had
  prices at least 15% above normal.
* Telegram alerts: `mp_new_alerts()`, `mp_alert_messages()`,
  `mp_send_telegram()` and `scripts/notify_telegram.R`. After each weekly
  run, every market newly on alert gets a message saying how far it is
  from normal, how confident, why (arrivals, a leading market) and its
  crop's track record. Needs the `TELEGRAM_BOT_TOKEN` and
  `TELEGRAM_CHAT_ID` secrets; without them the step only prints what it
  would send, and it can never stop the bulletin from publishing.

## Fixed

* Two ways a future price could reach a forecast through gap filling, found
  by a new, stricter test. They never fired on the real data (9,024
  forecasts at 24 cut-offs were unchanged), but could have:
  * the ripple model used a leading market's gap-filled week, which is
    interpolated from that market's next price;
  * filled weeks at the end of a refit's training window, interpolated from
    a price after it, were used to fit seasonal patterns and benchmarks.
* A Telegram error could carry the bot token inside its request object; it
  is now replaced by a plain error with only Telegram's description.

## Tests

* `tests/testthat/test-leakage.R`: rebuilds everything from daily data with
  the future deleted and checks that the last forecast before each cut-off
  is identical (fails 32 times without the fixes above); checks that
  real-time scores ignore later years; checks that the outlier filter
  keeps a real sixfold crisis.
* Tests for the log (it only grows, and refuses to append if its columns
  change), the scoring, the alert record, the messages and the Telegram
  sender. Shared simulated markets moved to `helper-markets.R`.

## Not changed, on purpose

* The outlier filter still compares each week with the weeks on both
  sides. A filter that only looked back would have deleted 16 real weeks
  of the panel's history, including the peak of the 2023 tomato crisis.
  The centred filter has flagged none.

# mandipulse 1.1.1 (24 December 2026)

* Fixed the weekly run failing with "series is not periodic or has less
  than two periods": a market with exactly 104 weeks of data reached
  `stl()`, which needs more than two full years. The seasonal profile now
  needs at least 105 weeks, and a failed fit skips that one market instead
  of stopping the run. (Released as a fix without a version bump; recorded
  here as 1.1.1.)

# mandipulse 1.1.0 (23 December 2026)

* All-India layer: `mp_india_daily()`, `mp_india_latest()` and
  `mp_india_states()` check every mandi that reports tomato, onion or
  potato against its own seasonal norm. New *All India* dashboard page,
  bulletin section, and `/india` and `/india/states` API endpoints. Markets
  renamed at the Agmarknet 2.0 move (November 2025) are joined only when
  the match is unambiguous.
* History for every market from data.gov.in's "Variety-wise Daily Market
  Prices" resource: `mp_ogd_backfill()`, `scripts/ogd_backfill.R` and the
  `ogd-backfill` workflow. Resumable, saves progress as it goes, tops up
  daily. Fills the gap between CEDA (October 2025) and the live feed.
* Panel `live_aliases` column: Bengaluru onion and tomato match the live
  data again; Kolar tomato comes back through the backfill.
* A data.gov.in error reply (such as "Rate limit exceeded") is now an
  error, not an empty day.
* `mp_arrival_check()`: do arrival shortfalls come before price spikes?
* `mp_event_validation()`: leave-one-crisis-out threshold check, with
  recall, precision and F1.
* ETS and ARIMA(1,1,0) benchmark models and an interval score in the
  backtest.
* Fixed: the market selector no longer fails before a crop is chosen.

# mandipulse 1.0.1 (20 December 2026)

* Security and bug fixes. If a data file does not load, the dashboard and
  API keep the last complete data and retry after a minute; an empty table
  no longer causes errors. The API returns 400 when a parameter is given
  twice, echoes at most 40 characters of a request in errors, sends a
  `nosniff` header, and `/health` lists tables that failed to load. The
  dashboard's reload button fetches at most once a minute. Each workflow
  job has a time limit and only the permissions it needs.

# mandipulse 1.0.0 (20 December 2026)

* Phase 4: Shiny dashboard (`mp_app()`), plumber API (`mp_api()`), Docker
  image built and published by CI, and a workflow to deploy the dashboard
  to shinyapps.io.

# mandipulse 0.3.0 (20 December 2026)

* Phase 3: spillovers between markets (Granger tests, cross-correlation,
  pass-through), six forecast models, a walk-forward backtest with
  out-of-sample intervals, and thresholds recalibrated against nine known
  crises.

# mandipulse 0.2.0 (20 December 2026)

* Phase 2: CEDA history download, shock detection against seasonal norms,
  and a weekly Quarto bulletin on GitHub Pages.

# mandipulse 0.1.0 (20 December 2026)

* Phase 1: daily fetch from data.gov.in, cleaning, validation, Parquet
  storage and the daily GitHub Actions job.
