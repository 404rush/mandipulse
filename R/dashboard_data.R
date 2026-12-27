#' Where the dashboard and API read their data
#'
#' Either a local `data` folder or a URL serving one. By default this is the
#' project's GitHub repository, so a hosted dashboard or API always shows
#' the latest weekly analysis without being redeployed. Set the
#' `MANDIPULSE_DATA` environment variable to change it, for example to
#' `"data"` when running from a local clone.
#'
#' @return A path or URL.
#' @export
mp_data_source <- function() {
  src <- Sys.getenv("MANDIPULSE_DATA")
  if (nzchar(src)) src else "https://raw.githubusercontent.com/404rush/mandipulse/main/data"
}

#' Load the weekly analysis tables
#'
#' Reads the tables written by the weekly pipeline (`data/analysis/`) and
#' the market panel. Results are cached for `ttl` seconds per source, so a
#' dashboard or API serving many requests reads the files once an hour.
#'
#' A table that cannot be read (a failed download or a broken file) comes
#' back empty but with its usual columns, so the dashboard and API show
#' "no data" instead of failing. Such a partial load is never kept in place
#' of a complete one: if an earlier complete load is cached, it is returned
#' instead, and a partial load is retried after `retry` seconds rather than
#' kept for the full `ttl`.
#'
#' @param source Output of [mp_data_source()], a folder or URL.
#' @param ttl Cache lifetime in seconds. Use 0 to force a reload.
#' @param retry Seconds before a partial load is tried again.
#' @return A list of tibbles (`latest`, `recent`, `forecasts`, `spillovers`,
#'   `ripple`, `accuracy`, `breadth`, `episodes`, `india`, `india_states`,
#'   `thresholds`, `leave_one_out`, `arrival_check`, `accuracy_by_market`,
#'   `calibration`, `record`, `live_accuracy`, `stability`, `panel`) plus `as_of`
#'   (the latest data week), `source`, `loaded_at` and `missing` (the
#'   tables that could not be read, if any).
#' @export
mp_load_dashboard <- function(source = mp_data_source(), ttl = 3600, retry = 60) {
  hit <- .dash_cache[[source]]
  if (!is.null(hit) && ttl > 0) {
    age <- as.numeric(difftime(Sys.time(), hit$loaded_at, units = "secs"))
    if (age < if (length(hit$missing)) min(ttl, retry) else ttl) return(hit)
  }
  missing <- character()
  get <- function(name, dates = character()) {
    path <- if (grepl("^https?://", source)) {
      paste0(sub("/$", "", source), "/analysis/", name, ".csv")
    } else file.path(source, "analysis", paste0(name, ".csv"))
    df <- tryCatch(
      utils::read.csv(path, stringsAsFactors = FALSE, na.strings = ""),
      error = function(e) NULL,
      warning = function(w) NULL
    )
    if (is.null(df)) {
      # Newer tables may not exist yet in an older data folder; their
      # absence is not a failed load.
      if (!name %in% .dash_optional) missing <<- c(missing, name)
      df <- data.frame()
    }
    # Add any expected column the file lacks, so code reading it never
    # meets a table without its usual columns.
    for (col in setdiff(.dash_tables[[name]], names(df))) df[[col]] <- rep(NA, nrow(df))
    for (d in intersect(dates, names(df))) df[[d]] <- as.Date(df[[d]])
    tibble::as_tibble(df)
  }
  out <- list(
    latest = get("latest_prices", c("week", "as_of")),
    recent = get("recent_prices", "week"),
    forecasts = get("forecasts", c("origin", "target_week")),
    spillovers = get("spillovers"),
    ripple = get("ripple_watch"),
    accuracy = get("forecast_accuracy"),
    breadth = get("breadth"),
    episodes = get("price_episodes", c("start", "end", "peak_week")),
    india = get("india_latest", "week"),
    india_states = get("india_states"),
    thresholds = get("event_thresholds"),
    leave_one_out = get("event_leave_one_out"),
    arrival_check = get("arrival_check"),
    accuracy_by_market = get("forecast_accuracy_by_market"),
    calibration = get("calibration"),
    record = get("forecast_record", c("logged_on", "origin", "target_week")),
    live_accuracy = get("live_accuracy"),
    stability = get("spillover_stability"),
    since_freeze = get("since_freeze"),
    objective = get("objective_check"),
    panel = mp_panel()
  )
  if (length(missing) && !is.null(hit) && !length(hit$missing)) {
    # Keep serving the last complete load, and try again after `retry`.
    hit$loaded_at <- Sys.time() - max(0, ttl - retry)
    .dash_cache[[source]] <- hit
    return(hit)
  }
  if (nrow(out$latest) == 0) {
    stop("No analysis tables found at ", source,
         ". Run the weekly pipeline first, or set MANDIPULSE_DATA.", call. = FALSE)
  }
  out$as_of <- max(out$latest$week, na.rm = TRUE)
  out$source <- source
  out$loaded_at <- Sys.time()
  out$missing <- missing
  .dash_cache[[source]] <- out
  out
}

.dash_cache <- new.env(parent = emptyenv())

# The columns of each weekly analysis table, as the weekly pipeline writes
# them. Used to give a table that failed to load its usual shape.
.dash_tables <- list(
  latest_prices = c("series_id", "commodity", "role", "market", "week", "value", "n_days",
                    "filled", "implausible", "repeated", "norm_value", "lower", "upper", "pct_vs_norm",
                    "z", "signal", "direction", "run_weeks", "confidence",
                    "baseline_age_weeks", "sigma", "status", "weeks_since_data", "as_of"),
  recent_prices = c("series_id", "week", "value", "norm_value", "lower", "upper",
                    "pct_vs_norm", "z", "signal", "direction"),
  forecasts = c("series_id", "origin", "h", "target_week", "model", "forecast", "lo", "hi",
                "leader", "note", "part_season", "part_normal", "part_momentum", "part_leader",
                "part_constant", "why"),
  spillovers = c("commodity", "market_a", "market_b", "n_weeks", "corr_same_week",
                 "best_lag", "corr_best", "granger_p_a_to_b", "granger_p_b_to_a",
                 "pass_through_a_to_b", "pass_through_b_to_a", "granger_q_a_to_b",
                 "granger_q_b_to_a", "leader"),
  ripple_watch = c("commodity", "source", "source_signal", "source_direction",
                   "source_pct_vs_norm", "follower", "lag_weeks", "pass_through",
                   "follower_pct_vs_norm"),
  forecast_accuracy = c("model", "h", "n", "mape", "skill", "coverage", "interval_score"),
  breadth = c("commodity", "markets", "current", "alerts", "watches", "up", "down",
              "low_confidence", "median_pct_vs_norm"),
  price_episodes = c("series_id", "direction", "start", "end", "weeks", "peak_week",
                     "peak_pct_vs_norm", "peak_z"),
  india_latest = c("series_id", "commodity", "state", "district", "market", "week", "value",
                   "norm_value", "pct_vs_norm", "z", "signal", "direction", "confidence",
                   "status", "norm_source", "weeks_since_data", "lat", "lon", "located",
                   "quality_score", "quality_grade"),
  india_states = c("commodity", "state", "markets", "alerts_up", "alerts_down",
                   "watches_up", "watches_down", "median_pct_vs_norm"),
  event_thresholds = c("z_threshold", "cases", "alarm_episodes", "recall", "precision", "f1"),
  event_leave_one_out = c("event", "commodity", "threshold_chosen_without_it", "cases",
                          "share_caught", "median_weeks_after_start"),
  arrival_check = c("commodity", "markets", "shortfall_starts", "spike_after_shortfall",
                    "spike_base_rate", "lift", "median_lead_weeks"),
  forecast_accuracy_by_market = c("series_id", "model", "h", "n", "mape", "skill", "coverage",
                                  "interval_score"),
  calibration = c("commodity", "h", "weeks", "n", "mape", "coverage", "below", "above"),
  forecast_record = c("logged_on", "series_id", "origin", "h", "target_week", "model",
                      "forecast", "lo", "hi", "actual", "at_origin", "error", "naive_error",
                      "in_range", "status"),
  live_accuracy = c("h", "logged", "scored", "mape", "mape_naive", "coverage"),
  spillover_stability = c("commodity", "from", "to", "windows", "windows_linked", "share",
                          "in_latest", "pass_through_median", "pass_through_low",
                          "pass_through_high", "stable"),
  since_freeze = c("h", "n_scored", "n_waiting", "mape", "mape_naive", "skill", "coverage",
                   "backtest_mape", "backtest_coverage"),
  objective_check = c("definition", "set", "period", "level", "events", "scored", "caught",
                      "median_weeks", "alarm_episodes", "alarm_share")
)

# Tables added in version 1.1.0. A data folder from before then lacks them,
# which is not an error.
.dash_optional <- c("india_latest", "india_states", "event_thresholds",
                    "event_leave_one_out", "arrival_check", "forecast_accuracy_by_market",
                    "calibration", "forecast_record", "live_accuracy",
                    "spillover_stability", "since_freeze", "objective_check")
