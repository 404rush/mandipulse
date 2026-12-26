#' How well calibrated are the forecast ranges?
#'
#' For the backtest forecasts from `start` on: the typical error and how
#' often the 80% range held the outcome, with the misses split into below
#' and above the range. Broken down by crop and horizon, and by whether the
#' target week fell inside a documented crisis ([mp_known_events()]) or in
#' an ordinary week. A well-calibrated 80% range holds about 80% of
#' outcomes, with misses split evenly.
#'
#' @param bt Output of [mp_backtest()].
#' @param panel Output of [mp_load_panel()].
#' @param events Output of [mp_known_events()].
#' @param model Model to judge.
#' @param start First forecast origin to include.
#' @return `commodity` (a crop or `"All"`), `h`, `weeks` (`"All"`,
#'   `"Ordinary"` or `"Crisis"`), `n`, `mape`, `coverage`, `below` and
#'   `above` (shares of outcomes under and over the range).
#' @export
mp_calibration <- function(bt, panel, events = mp_known_events(), model = "blend",
                           start = "2019-01-01") {
  d <- bt[bt$model == model & bt$origin >= as.Date(start) &
            !is.na(bt$pred) & !is.na(bt$actual) & !is.na(bt$lo) & !is.na(bt$hi), ]
  d$commodity <- panel$commodity[match(d$series_id, panel$series_id)]
  target <- d$origin + 7L * d$h
  d$crisis <- FALSE
  for (i in seq_len(nrow(events))) {
    d$crisis <- d$crisis | (tolower(d$commodity) == tolower(events$commodity[i]) &
                              target >= events$from[i] & target <= events$to[i])
  }
  summarise <- function(x) {
    tibble::tibble(n = nrow(x),
                   mape = mean(abs(exp(x$pred - x$actual) - 1)),
                   coverage = mean(x$actual >= x$lo & x$actual <= x$hi),
                   below = mean(x$actual < x$lo),
                   above = mean(x$actual > x$hi))
  }
  rows <- list()
  for (crop in c("All", sort(unique(d$commodity)))) {
    for (h in sort(unique(d$h))) {
      x <- d[(crop == "All" | d$commodity == crop) & d$h == h, ]
      for (weeks in c("All", "Ordinary", "Crisis")) {
        y <- switch(weeks, All = x, Ordinary = x[!x$crisis, ], Crisis = x[x$crisis, ])
        if (nrow(y) == 0) next
        rows[[length(rows) + 1]] <- cbind(
          tibble::tibble(commodity = crop, h = as.integer(h), weeks = weeks), summarise(y))
      }
    }
  }
  if (length(rows) == 0) {
    return(tibble::tibble(commodity = character(), h = integer(), weeks = character(),
                          n = integer(), mape = numeric(), coverage = numeric(),
                          below = numeric(), above = numeric()))
  }
  tibble::as_tibble(do.call(rbind, rows))
}

#' Every logged forecast, with what happened
#'
#' One row per forecast in the permanent log ([mp_log_week()]): the
#' forecast and its 80% range, and, once its target week has a real
#' (not gap-filled) price, the actual price, the error, whether the range
#' held it, and the error of "no change" (the price at the origin).
#'
#' @param log Output of [mp_read_log()].
#' @param weekly Weekly prices ([mp_weekly_series()]).
#' @return The log's forecast columns plus `actual`, `at_origin`, `error`
#'   (forecast over actual, minus 1), `naive_error`, `in_range` and `status`
#'   (`"scored"`, `"waiting"` for a week not yet over, or `"no price"` when
#'   the week passed without a report).
#' @export
mp_forecast_record <- function(log, weekly) {
  fc <- log$forecasts
  if (is.null(fc) || nrow(fc) == 0) {
    return(tibble::tibble(logged_on = as.Date(character()), series_id = character(),
                          origin = as.Date(character()), h = integer(),
                          target_week = as.Date(character()), model = character(),
                          forecast = numeric(), lo = numeric(), hi = numeric(),
                          actual = numeric(), at_origin = numeric(), error = numeric(),
                          naive_error = numeric(), in_range = logical(), status = character()))
  }
  real <- weekly[!is.na(weekly$value) & !(weekly$filled %in% TRUE), c("series_id", "week", "value")]
  key <- paste(real$series_id, real$week)
  fc$actual <- real$value[match(paste(fc$series_id, fc$target_week), key)]
  fc$at_origin <- real$value[match(paste(fc$series_id, fc$origin), key)]
  fc$error <- fc$forecast / fc$actual - 1
  fc$naive_error <- fc$at_origin / fc$actual - 1
  fc$in_range <- fc$actual >= fc$lo & fc$actual <= fc$hi
  # The latest week processed for any market: a target up to then with no
  # real price was not reported (or only gap-filled).
  latest <- if (nrow(weekly)) max(weekly$week) else as.Date(NA)
  fc$status <- ifelse(!is.na(fc$actual), "scored",
               ifelse(is.na(latest) | fc$target_week > latest, "waiting", "no price"))
  fc[order(fc$target_week, fc$series_id, decreasing = TRUE), ]
}
