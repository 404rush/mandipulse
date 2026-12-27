#' The frozen rules
#'
#' Every result on past data was produced after looking at that past data,
#' so the only clean test of MandiPulse is data that arrives after its rules
#' were fixed. On 27 December 2026 (version 1.8.0) the alert thresholds,
#' the seasonal norm and the forecast model were frozen and written to
#' `inst/extdata/frozen_rules.csv`. A test fails if any of the package
#' defaults drift from that file, so a change to a rule needs a new freeze
#' date, and results after the freeze are reported apart from everything
#' before it ([mp_since_freeze()], [mp_objective_check()]).
#'
#' @param path CSV with `rule`, `value` and `meaning`.
#' @return A tibble with the rules, and the attribute `frozen_on` (a Date).
#' @export
mp_frozen_rules <- function(path = system.file("extdata", "frozen_rules.csv", package = "mandipulse")) {
  r <- tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE, colClasses = "character"))
  attr(r, "frozen_on") <- as.Date(r$value[r$rule == "frozen_on"])
  r
}

#' The date the rules were frozen
#'
#' @inheritParams mp_frozen_rules
#' @return A Date.
#' @export
mp_frozen_on <- function(path = system.file("extdata", "frozen_rules.csv", package = "mandipulse")) {
  attr(mp_frozen_rules(path), "frozen_on")
}

#' How the forecasts have done since the rules were frozen
#'
#' Scores the live forecasts logged on or after the freeze date
#' ([mp_frozen_on()]) whose target week has a real price
#' ([mp_forecast_record()]), by horizon and for all horizons, against
#' "no change" from the same week. These forecasts were made before their
#' outcomes existed, by rules that can no longer be tuned to them. Next to
#' them, `backtest_mape` and `backtest_coverage` give the 2019 onwards
#' backtest for comparison.
#'
#' @param record Output of [mp_forecast_record()].
#' @param backtest_summary Optional output of [mp_backtest_summary()] by
#'   model and horizon (for the `blend` and `naive` rows).
#' @param calibration Optional output of [mp_calibration()].
#' @param frozen_on Freeze date.
#' @param model Model to score.
#' @return One row per horizon and one for all (`h = NA`): `n_scored`,
#'   `n_waiting`, `mape`, `mape_naive`, `skill` (1 minus the ratio of mean
#'   absolute log errors), `coverage` (share inside the 80% range),
#'   `backtest_mape` and `backtest_coverage`. Numbers are `NA` until there
#'   are scored forecasts.
#' @export
mp_since_freeze <- function(record, backtest_summary = NULL, calibration = NULL,
                            frozen_on = mp_frozen_on(), model = "blend") {
  r <- record[record$model %in% model & as.Date(record$logged_on) >= frozen_on, ]
  hs <- sort(unique(c(1:4, r$h)))
  one <- function(x, h) {
    s <- x[x$status %in% "scored" & !is.na(x$naive_error), ]
    err <- abs(log1p(s$error))
    nerr <- abs(log1p(s$naive_error))
    bt <- if (!is.null(backtest_summary) && nrow(backtest_summary) > 0 && !is.na(h)) {
      backtest_summary$mape[backtest_summary$model == model & backtest_summary$h == h][1]
    } else NA_real_
    cv <- if (!is.null(calibration) && nrow(calibration) > 0 && !is.na(h)) {
      calibration$coverage[calibration$commodity == "All" & calibration$weeks == "All" &
                             calibration$h == h][1]
    } else NA_real_
    tibble::tibble(
      h = as.integer(h), n_scored = nrow(s), n_waiting = sum(x$status %in% "waiting"),
      mape = if (nrow(s)) mean(abs(s$error)) else NA_real_,
      mape_naive = if (nrow(s)) mean(abs(s$naive_error)) else NA_real_,
      skill = if (nrow(s) && sum(nerr) > 0) 1 - sum(err) / sum(nerr) else NA_real_,
      coverage = if (nrow(s)) mean(s$in_range) else NA_real_,
      backtest_mape = bt, backtest_coverage = cv
    )
  }
  rows <- lapply(hs, function(h) one(r[r$h == h, ], h))
  out <- dplyr::bind_rows(c(rows, list(one(r, NA))))
  attr(out, "frozen_on") <- frozen_on
  out
}
