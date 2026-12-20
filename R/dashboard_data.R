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
#'   `ripple`, `accuracy`, `breadth`, `episodes`, `panel`) plus `as_of`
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
      missing <<- c(missing, name)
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
                    "filled", "implausible", "norm_value", "lower", "upper", "pct_vs_norm",
                    "z", "signal", "direction", "run_weeks", "confidence",
                    "baseline_age_weeks", "sigma", "status", "weeks_since_data", "as_of"),
  recent_prices = c("series_id", "week", "value", "norm_value", "lower", "upper",
                    "pct_vs_norm", "z", "signal", "direction"),
  forecasts = c("series_id", "origin", "h", "target_week", "model", "forecast", "lo", "hi",
                "leader", "note"),
  spillovers = c("commodity", "market_a", "market_b", "n_weeks", "corr_same_week",
                 "best_lag", "corr_best", "granger_p_a_to_b", "granger_p_b_to_a",
                 "pass_through_a_to_b", "pass_through_b_to_a", "granger_q_a_to_b",
                 "granger_q_b_to_a", "leader"),
  ripple_watch = c("commodity", "source", "source_signal", "source_direction",
                   "source_pct_vs_norm", "follower", "lag_weeks", "pass_through",
                   "follower_pct_vs_norm"),
  forecast_accuracy = c("model", "h", "n", "mape", "skill", "coverage"),
  breadth = c("commodity", "markets", "current", "alerts", "watches", "up", "down",
              "low_confidence", "median_pct_vs_norm"),
  price_episodes = c("series_id", "direction", "start", "end", "weeks", "peak_week",
                     "peak_pct_vs_norm", "peak_z")
)
