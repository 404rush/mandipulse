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

#' Are forecasts worse when a market has reported less?
#'
#' Splits the backtest forecasts by how many of the `window` weeks up to the
#' forecast week had a real price (gap-filled weeks do not count), and
#' scores each group against "no change". The blend falls back to simpler
#' parts when recent data are missing, so this shows how much a patchy feed
#' costs.
#'
#' @param bt Output of [mp_backtest()].
#' @param weekly Output of [mp_weekly_series()] for the same series.
#' @param model Model to judge.
#' @param from First forecast origin to include.
#' @param window Weeks to look back.
#' @return One row per group and horizon: `reported` (`"all 13"`, `"9-12"`,
#'   `"6-8"` or `"under 6"` for the default window), `h`, `n`, `mape`,
#'   `mape_naive`, `skill` and `coverage` (share inside the 80% range).
#' @export
mp_accuracy_by_reporting <- function(bt, weekly, model = "blend", from = "2019-01-01",
                                     window = 13) {
  empty <- tibble::tibble(reported = character(), h = integer(), n = integer(),
                          mape = numeric(), mape_naive = numeric(), skill = numeric(),
                          coverage = numeric())
  if (nrow(bt) == 0 || nrow(weekly) == 0) return(empty)
  all <- comparable_cases(bt[bt$origin >= as.Date(from), ])
  cc <- all[all$model == model, ]
  if (nrow(cc) == 0) return(empty)
  nv <- all[all$model == "naive", c("series_id", "origin", "h", "pred")]
  names(nv)[4] <- "pred_naive"
  cc <- dplyr::left_join(cc, nv, by = c("series_id", "origin", "h"))
  real <- weekly[!(weekly$filled %in% TRUE) & !is.na(weekly$value), c("series_id", "week")]
  real_key <- paste(real$series_id, real$week)
  o <- unique(cc[c("series_id", "origin")])
  o$n_real <- vapply(seq_len(nrow(o)), function(i) {
    sum(paste(o$series_id[i], o$origin[i] - 7 * (0:(window - 1))) %in% real_key)
  }, numeric(1))
  cc$n_real <- o$n_real[match(paste(cc$series_id, cc$origin), paste(o$series_id, o$origin))]
  lo <- floor(window * 0.75)
  mid <- floor(window * 0.5)
  cc$reported <- ifelse(cc$n_real >= window, paste("all", window),
                 ifelse(cc$n_real >= lo, paste0(lo, "-", window - 1),
                 ifelse(cc$n_real >= mid, paste0(mid, "-", lo - 1), paste("under", mid))))
  err <- abs(cc$actual - cc$pred)
  has_range <- all(c("lo", "hi") %in% names(cc))

  out <- lapply(split(seq_len(nrow(cc)), list(cc$reported, cc$h), drop = TRUE), function(ix) {
    x <- cc[ix, ]
    tibble::tibble(
      reported = x$reported[1], h = as.integer(x$h[1]), n = nrow(x),
      mape = mean(abs(exp(x$pred - x$actual) - 1)),
      mape_naive = mean(abs(exp(x$pred_naive - x$actual) - 1)),
      skill = 1 - sum(err[ix]) / sum(x$naive_err),
      coverage = if (has_range) mean(x$actual >= x$lo & x$actual <= x$hi) else NA_real_
    )
  })
  out <- dplyr::bind_rows(out)
  lv <- c(paste("all", window), paste0(lo, "-", window - 1), paste0(mid, "-", lo - 1),
          paste("under", mid))
  out[order(match(out$reported, lv), out$h), ]
}
