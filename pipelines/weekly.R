# The weekly Mandi Pulse analysis: stitch sources, detect shocks, save
# small tables for the bulletin. It reads saved files only and never calls
# an API, so it is cheap to rerun.
#
# Run it with:
#   Sys.setenv(TAR_PROJECT = "weekly"); targets::tar_make()

library(targets)

tar_option_set(packages = "mandipulse")

always <- tar_cue(mode = "always")

list(
  # Inputs: re-read every run, because new files arrive daily and monthly.
  tar_target(panel, mp_load_panel(), cue = always),
  tar_target(history_prices, mp_read_history("data/history", "prices"), cue = always),
  tar_target(history_arrivals, mp_read_history("data/history", "quantities"), cue = always),
  # Daily feed, manual exports and the data.gov.in backfill
  # (scripts/ogd_backfill.R). The same record from two sources counts once.
  tar_target(
    live_prices,
    mp_combine_prices(mp_read_store("data/raw"), mp_read_agmarknet_dir("data/manual"),
                      mp_read_ogd("data/ogd")),
    cue = always
  ),

  # Prices
  tar_target(daily_prices, mp_series_daily(panel, history_prices, live_prices)),
  tar_target(weekly_prices, mp_weekly_series(daily_prices, "modal_price")),
  tar_target(price_shocks, mp_detect_shocks(weekly_prices)),
  # The same, as it would have looked at the time: each year judged only
  # with what was known before it. Every historical score uses this.
  tar_target(price_shocks_rt, mp_detect_shocks(weekly_prices, realtime = TRUE)),
  tar_target(latest_prices, mp_latest_status(price_shocks, panel)),
  tar_target(breadth, mp_breadth(latest_prices)),
  tar_target(price_episodes, mp_shock_episodes(price_shocks_rt)),
  tar_target(event_check, mp_event_check(price_shocks_rt, panel)),
  # Thresholds checked out of sample: leave one crisis out at a time
  tar_target(event_validation, mp_event_validation(price_shocks_rt, panel)),

  # Arrivals (CEDA only, so they lag behind prices)
  tar_target(daily_arrivals, mp_arrivals_daily(panel, history_arrivals)),
  tar_target(
    weekly_arrivals,
    mp_weekly_series(daily_arrivals, "arrivals_tonnes", fun = mean)
  ),
  tar_target(
    arrival_shocks,
    mp_detect_shocks(weekly_arrivals, labels = c(up = "glut", down = "shortfall"))
  ),
  tar_target(latest_arrivals, mp_latest_status(arrival_shocks, panel)),
  # Do arrival shortfalls come before price spikes?
  tar_target(arrival_shocks_rt,
             mp_detect_shocks(weekly_arrivals, labels = c(up = "glut", down = "shortfall"),
                              realtime = TRUE)),
  tar_target(arrival_check, mp_arrival_check(price_shocks_rt, arrival_shocks_rt, panel)),

  # All India: every market with enough history, not just the panel.
  # Two years is the minimum for a seasonal norm here (the panel uses three).
  tar_target(india, mp_india_daily(live_prices)),
  # Small markets often re-enter the same price week after week; after three
  # identical weeks, further repeats count as not reported.
  tar_target(india_weekly, mp_weekly_series(india$daily, "modal_price", max_repeat = 3)),
  # Markets with under two years of history borrow a seasonal pattern from
  # long-history markets of the same crop and state (or crop nationally).
  tar_target(india_profiles, mp_pooled_profiles(india_weekly, india$info)),
  tar_target(india_shocks, mp_detect_shocks(india_weekly, min_weeks = 104,
                                            profiles = india_profiles)),
  # Each market placed at a point in its district, for distances.
  # How far to trust each market's reporting over the last year.
  tar_target(india_quality, mp_quality_score(india_weekly, india$info, data_quality)),
  tar_target(india_latest, {
    l <- mp_locate_markets(mp_india_latest(india_shocks, india$info))
    k <- match(l$series_id, india_quality$series_id)
    l$quality_score <- india_quality$score[k]
    l$quality_grade <- india_quality$grade[k]
    l
  }),
  tar_target(india_states, mp_india_states(india_latest)),

  # Spillovers between markets, and the markets a current shock may reach
  tar_target(spillovers, mp_spillovers(weekly_prices, panel)),
  # The same links refitted on rolling 6-year windows: which keep coming back?
  tar_target(spillover_stability, mp_spillover_stability(weekly_prices, panel)),
  tar_target(ripple_watch, mp_ripple_watch(latest_prices, spillovers)),

  # Forecasts: walk-forward backtest (about 40 s), then accuracy on
  # 2019 onwards, the period not used to choose the blend model
  tar_target(backtest, mp_backtest(weekly_prices, panel, start = "2012-01-02")),
  tar_target(
    forecast_accuracy,
    mp_backtest_summary(backtest[backtest$origin >= as.Date("2019-01-01"), ],
                        by = c("model", "h"))
  ),
  tar_target(
    forecast_accuracy_by_market,
    mp_backtest_summary(backtest[backtest$origin >= as.Date("2019-01-01") &
                                   backtest$model %in% c("naive", "blend"), ])
  ),
  # Is the blend's gain real for each crop and season, or luck?
  tar_target(
    forecast_breakdown,
    mp_accuracy_breakdown(backtest[backtest$origin >= as.Date("2019-01-01"), ], panel)
  ),
  # Ranges for the gain, a small-sample test, and the gain year by year.
  tar_target(forecast_gain, mp_gain_check(backtest, panel)),
  # How much a patchy feed costs: accuracy by weeks reported.
  tar_target(accuracy_by_reporting, mp_accuracy_by_reporting(backtest, weekly_prices)),
  tar_target(forecasts, mp_forecast_latest(weekly_prices, panel)),

  # Rain at the producing hubs (scripts/rain_update.R): the latest four
  # weeks against normal, and whether rain would improve the forecasts.
  # Both are empty until the first rain update.
  tar_target(rain_weekly, mp_read_rain("data/rain"), cue = always),
  tar_target(rain_watch, mp_rain_watch(rain_weekly)),
  tar_target(rain_experiment, mp_rain_experiment(backtest, rain_weekly, panel)),
  tar_target(rain_transmission, mp_rain_transmission(weekly_prices, rain_weekly, panel)),

  # How often past alerts held, from the real-time history
  tar_target(alert_record, mp_alert_record(price_shocks_rt, panel)),
  # Rises found by a fixed rule, not chosen by hand, and whether the
  # real-time alerts caught them.
  tar_target(objective_events, mp_objective_events(weekly_prices)),
  tar_target(objective_check, mp_objective_check(objective_events, price_shocks_rt, panel)),

  # The permanent log: this week's forecasts and alerts are appended (never
  # rewritten), then every logged forecast whose week has come is scored.
  tar_target(live_log, mp_log_week(forecasts, latest_prices, dir = "data/log"),
             cue = tar_cue("always")),
  tar_target(live_accuracy, {
    live_log
    mp_score_log(mp_read_log("data/log"), weekly_prices)
  }, cue = tar_cue("always")),
  tar_target(forecast_record, {
    live_log
    mp_forecast_record(mp_read_log("data/log"), weekly_prices)
  }, cue = tar_cue("always")),
  # Range calibration on 2019 onwards, in ordinary and crisis weeks.
  tar_target(calibration, mp_calibration(backtest, panel)),
  # The live forecasts made after the rules were frozen.
  tar_target(since_freeze, mp_since_freeze(forecast_record, forecast_accuracy, calibration)),

  tar_target(coverage, mp_panel_coverage(panel, live_prices, history_prices)),
  # Do CEDA and data.gov.in agree where both have prices?
  tar_target(source_check, mp_source_check(panel, history_prices, live_prices)),
  # How many markets report, against usual.
  tar_target(reporting_coverage, mp_reporting_coverage(india_weekly, india$info)),
  # What was left out, and why: impossible prices and repeated prices.
  tar_target(data_quality, mp_data_quality(live_prices, india_weekly, india$info)),

  tar_target(
    analysis_files,
    mp_write_analysis(list(
      # Only the columns the charts use, to keep weekly commits small.
      recent_prices = mp_recent(price_shocks, 110)[c(
        "series_id", "week", "value", "norm_value", "lower", "upper",
        "pct_vs_norm", "z", "signal", "direction"
      )],
      latest_prices = latest_prices,
      breadth = breadth,
      price_episodes = price_episodes,
      event_check = event_check,
      event_thresholds = event_validation$thresholds,
      event_leave_one_out = event_validation$leave_one_out,
      arrival_check = arrival_check,
      india_latest = india_latest,
      india_states = india_states,
      latest_arrivals = latest_arrivals,
      spillovers = spillovers,
      ripple_watch = ripple_watch,
      forecast_accuracy = forecast_accuracy,
      forecast_accuracy_by_market = forecast_accuracy_by_market,
      forecast_breakdown = forecast_breakdown,
      alert_record = alert_record,
      live_accuracy = live_accuracy,
      spillover_stability = spillover_stability,
      forecast_record = forecast_record,
      calibration = calibration,
      rain_watch = rain_watch,
      rain_experiment = rain_experiment,
      rain_transmission = rain_transmission,
      forecasts = forecasts,
      coverage = coverage,
      data_quality = data_quality,
      forecast_gain = forecast_gain,
      accuracy_by_reporting = accuracy_by_reporting,
      objective_events = objective_check$events,
      objective_check = objective_check$summary,
      since_freeze = since_freeze,
      source_check = source_check,
      reporting_coverage = reporting_coverage
    ), dir = "data/analysis"),
    format = "file"
  )
)
