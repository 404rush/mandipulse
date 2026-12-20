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
  tar_target(
    live_prices,
    dplyr::bind_rows(mp_read_store("data/raw"), mp_read_agmarknet_dir("data/manual")),
    cue = always
  ),

  # Prices
  tar_target(daily_prices, mp_series_daily(panel, history_prices, live_prices)),
  tar_target(weekly_prices, mp_weekly_series(daily_prices, "modal_price")),
  tar_target(price_shocks, mp_detect_shocks(weekly_prices)),
  tar_target(latest_prices, mp_latest_status(price_shocks, panel)),
  tar_target(breadth, mp_breadth(latest_prices)),
  tar_target(price_episodes, mp_shock_episodes(price_shocks)),
  tar_target(event_check, mp_event_check(price_shocks, panel)),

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

  # Spillovers between markets, and the markets a current shock may reach
  tar_target(spillovers, mp_spillovers(weekly_prices, panel)),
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
  tar_target(forecasts, mp_forecast_latest(weekly_prices, panel)),

  tar_target(coverage, mp_panel_coverage(panel, live_prices, history_prices)),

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
      latest_arrivals = latest_arrivals,
      spillovers = spillovers,
      ripple_watch = ripple_watch,
      forecast_accuracy = forecast_accuracy,
      forecast_accuracy_by_market = forecast_accuracy_by_market,
      forecasts = forecasts,
      coverage = coverage
    ), dir = "data/analysis"),
    format = "file"
  )
)
