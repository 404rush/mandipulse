Changelog: all notable changes to Mandi Pulse, newest first. Dates are IST.
Versions follow the `Version` field in `DESCRIPTION`.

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

Honest scoring. An outside review asked whether the published results used
hindsight. Testing showed that the forecasts did not, but the historical
alert scores did; this release fixes that and adds a permanent record.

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
