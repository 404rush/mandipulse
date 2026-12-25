# The daily Mandi Pulse pipeline.
# Run it with targets::tar_make(); draw it with targets::tar_visnetwork().
# GitHub Actions runs it every evening (see .github/workflows/daily-update.yaml).

library(targets)

tar_option_set(packages = "mandipulse")

list(
  # Always refetch: the API only serves recent days, so every run matters.
  tar_target(
    raw_snapshot,
    mp_fetch_watchlist(),
    cue = tar_cue(mode = "always")
  ),
  tar_target(
    prices,
    mp_keep_commodities(mp_clean_prices(raw_snapshot))
  ),
  tar_target(checks, mp_validate_prices(prices)),

  # Log the checks before enforcing them, so failed runs are recorded too.
  tar_target(checks_log, mp_log_checks(checks), format = "file"),
  tar_target(valid_prices, {
    checks_log
    mp_assert_valid(checks)
    mp_drop_invalid(prices)
  }),

  tar_target(
    snapshot_files,
    mp_write_snapshot(valid_prices, "data/raw"),
    format = "file"
  ),
  tar_target(history, {
    snapshot_files
    mp_read_store("data/raw")
  }),
  tar_target(daily_summary, mp_daily_summary(history)),
  tar_target(
    summary_csv,
    {
      path <- "data/summary/daily_summary.csv"
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      utils::write.csv(daily_summary, path, row.names = FALSE)
      path
    },
    format = "file"
  )
)

# ﹏𓊝﹏
