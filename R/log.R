#' Keep a permanent record of each week's forecasts and alerts
#'
#' A backtest can always be rerun with hindsight. A log written at the time
#' cannot, so it is the honest test of a forecasting system. Each weekly
#' run appends that week's forecasts and alerts to two CSV files:
#'
#' * `forecasts.csv`: one row per market, horizon and forecast origin.
#' * `alerts.csv`: one row per market on watch or alert in the latest week.
#'
#' Rows are only ever added. A forecast or alert already in the log (same
#' market, origin and horizon, or same market and week) is never written
#' again or changed, so running the same week twice changes nothing, and
#' git history shows the log was never edited.
#'
#' @param forecasts Output of [mp_forecast_latest()].
#' @param latest Output of [mp_latest_status()] for prices.
#' @param dir Folder for the log files.
#' @param logged_on Date written in the `logged_on` column.
#' @return Invisibly, the number of new forecast and alert rows.
#' @export
mp_log_week <- function(forecasts, latest, dir = "data/log",
                        logged_on = as.Date(format(Sys.time(), tz = "Asia/Kolkata"))) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  fc <- forecasts[!is.na(forecasts$forecast), ]
  fc <- tibble::tibble(logged_on = as.Date(logged_on), series_id = fc$series_id,
                       origin = as.Date(fc$origin), h = as.integer(fc$h),
                       target_week = as.Date(fc$target_week), model = fc$model,
                       forecast = fc$forecast, lo = fc$lo, hi = fc$hi)
  cur <- latest[latest$signal %in% c("watch", "alert") & latest$weeks_since_data %in% 0, ]
  al <- tibble::tibble(logged_on = as.Date(logged_on), series_id = cur$series_id,
                       week = as.Date(cur$week), signal = cur$signal, direction = cur$direction,
                       value = cur$value, norm_value = cur$norm_value,
                       pct_vs_norm = cur$pct_vs_norm, z = cur$z, confidence = cur$confidence)
  n_fc <- append_new(fc, file.path(dir, "forecasts.csv"), c("series_id", "origin", "h"))
  n_al <- append_new(al, file.path(dir, "alerts.csv"), c("series_id", "week"))
  invisible(c(forecasts = n_fc, alerts = n_al))
}

#' Read the permanent log
#'
#' @param dir Folder written by [mp_log_week()].
#' @return A list with `forecasts` and `alerts` (empty tibbles if none yet).
#' @export
mp_read_log <- function(dir = "data/log") {
  rd <- function(name, dates) {
    path <- file.path(dir, paste0(name, ".csv"))
    if (!file.exists(path)) return(tibble::tibble())
    x <- tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE))
    for (d in intersect(dates, names(x))) x[[d]] <- as.Date(x[[d]])
    x
  }
  list(forecasts = rd("forecasts", c("logged_on", "origin", "target_week")),
       alerts = rd("alerts", c("logged_on", "week")))
}

#' Score logged forecasts against what happened
#'
#' @param log Output of [mp_read_log()].
#' @param weekly Weekly prices ([mp_weekly_series()]); only weeks with a
#'   real price (not gap-filled) count as outcomes.
#' @return One row per horizon: forecasts logged, forecasts whose target
#'   week has a price (`scored`), `mape`, `mape_naive` (the price at the
#'   origin as the forecast) and `coverage` of the 80% range.
#' @export
mp_score_log <- function(log, weekly) {
  fc <- log$forecasts
  empty <- tibble::tibble(h = integer(), logged = integer(), scored = integer(),
                          mape = numeric(), mape_naive = numeric(), coverage = numeric())
  if (nrow(fc) == 0) return(empty)
  real <- weekly[!is.na(weekly$value) & !(weekly$filled %in% TRUE), c("series_id", "week", "value")]
  fc$actual <- real$value[match(paste(fc$series_id, fc$target_week), paste(real$series_id, real$week))]
  fc$at_origin <- real$value[match(paste(fc$series_id, fc$origin), paste(real$series_id, real$week))]
  out <- fc |>
    dplyr::group_by(.data$h) |>
    dplyr::summarise(
      logged = dplyr::n(),
      scored = sum(!is.na(.data$actual)),
      mape = mean(abs(.data$forecast / .data$actual - 1), na.rm = TRUE),
      mape_naive = mean(abs(.data$at_origin / .data$actual - 1), na.rm = TRUE),
      coverage = mean(.data$actual >= .data$lo & .data$actual <= .data$hi, na.rm = TRUE),
      .groups = "drop"
    )
  out$mape[out$scored == 0] <- NA_real_
  out$mape_naive[out$scored == 0] <- NA_real_
  out$coverage[out$scored == 0] <- NA_real_
  out
}

#' How often did past alerts hold?
#'
#' For the start of every alert episode in the real-time history (each year
#' judged only with what was known before it, see [mp_detect_shocks()]),
#' checks the price `horizon` weeks later. An alert "held" if the price was
#' still at least `min_pct` beyond the alert week's norm in the same
#' direction. This is what a reader of a new alert wants to know: how often
#' alerts like it were more than a blip.
#'
#' @param shocks Real-time output of [mp_detect_shocks()].
#' @param panel Output of [mp_load_panel()].
#' @param horizon Weeks ahead to check.
#' @param min_pct Distance from the norm that still counts.
#' @param since First week to count.
#' @return One row per commodity and direction, and one for all: `alerts`,
#'   `held` (share), `median_change` (price change over `horizon` weeks).
#' @export
mp_alert_record <- function(shocks, panel, horizon = 4, min_pct = 0.15, since = "2008-01-01") {
  s <- shocks[order(shocks$series_id, shocks$week), ]
  s <- s[s$week >= as.Date(since), ]
  n <- nrow(s)
  prev_alert <- c(FALSE, s$signal[-n] %in% "alert" & s$series_id[-n] == s$series_id[-1])
  a <- s[s$signal %in% "alert" & !prev_alert & !is.na(s$direction), ]
  empty <- tibble::tibble(commodity = character(), direction = character(),
                          alerts = integer(), held = numeric(), median_change = numeric())
  if (nrow(a) == 0) return(empty)
  key <- paste(s$series_id, s$week)
  later <- match(paste(a$series_id, a$week + 7 * horizon), key)
  a$later_value <- s$value[later]
  a$later_value[s$filled[later] %in% TRUE] <- NA
  a <- a[!is.na(a$later_value), ]
  if (nrow(a) == 0) return(empty)
  up <- a$z > 0
  dist <- a$later_value / a$norm_value - 1
  a$held <- ifelse(up, dist >= min_pct, dist <= -min_pct)
  a$change <- a$later_value / a$value - 1
  a$commodity <- panel$commodity[match(a$series_id, panel$series_id)]
  part <- function(x, com, dir) {
    tibble::tibble(commodity = com, direction = dir, alerts = nrow(x),
                   held = mean(x$held), median_change = stats::median(x$change))
  }
  rows <- list()
  for (com in sort(unique(a$commodity))) for (dir in sort(unique(a$direction))) {
    x <- a[a$commodity == com & a$direction == dir, ]
    if (nrow(x) > 0) rows[[length(rows) + 1]] <- part(x, com, dir)
  }
  for (dir in sort(unique(a$direction))) rows[[length(rows) + 1]] <- part(a[a$direction == dir, ], "All", dir)
  dplyr::bind_rows(rows)
}

# Append rows whose key is not in the file yet. Never rewrites the file.
append_new <- function(rows, path, key) {
  if (nrow(rows) == 0) return(0L)
  if (file.exists(path)) {
    old <- utils::read.csv(path, stringsAsFactors = FALSE)
    if (!identical(names(old), names(rows))) {
      stop("The columns of ", path, " have changed; refusing to append.", call. = FALSE)
    }
    have <- do.call(paste, lapply(key, function(k) as.character(old[[k]])))
    new <- do.call(paste, lapply(key, function(k) as.character(rows[[k]])))
    rows <- rows[!new %in% have, ]
    if (nrow(rows) == 0) return(0L)
    utils::write.table(rows, path, sep = ",", row.names = FALSE, col.names = FALSE,
                       append = TRUE, qmethod = "double")
  } else {
    utils::write.csv(rows, path, row.names = FALSE)
  }
  nrow(rows)
}
