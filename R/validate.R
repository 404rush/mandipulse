#' Run data quality checks on cleaned prices
#'
#' Checks marked `error` stop the pipeline in [mp_assert_valid()]. Checks
#' marked `warn` are recorded but let the run continue, because Agmarknet
#' data has known quirks (missing modal prices, min/max swapped, a record
#' with no market or date, a date in the future) that should be counted, not
#' hidden. Records with a missing key or a future date are then dropped by
#' [mp_drop_invalid()], so one bad record cannot throw away the whole day's
#' feed.
#'
#' @param prices Output of [mp_clean_prices()].
#' @param today Reference date for the future-date check.
#' @return A tibble with one row per check: `check`, `severity`, `n_fail`
#'   and `ok`.
#' @export
mp_validate_prices <- function(prices, today = Sys.Date()) {
  key_na <- !stats::complete.cases(
    prices[c("state", "market", "commodity", "arrival_date")]
  )
  dup <- duplicated(prices[.key_cols])
  price_vals <- c(prices$min_price, prices$max_price, prices$modal_price)

  checks <- tibble::tribble(
    ~check,              ~severity, ~n_fail,
    "has_rows",          "error",   as.integer(nrow(prices) == 0),
    "no_missing_keys",   "warn",    sum(key_na),
    "unique_keys",       "error",   sum(dup),
    "no_future_dates",   "warn",    sum(prices$arrival_date > today + 1, na.rm = TRUE),
    "modal_price_known", "warn",    sum(is.na(prices$modal_price)),
    "prices_positive",   "warn",    sum(price_vals <= 0, na.rm = TRUE),
    "price_order",       "warn",    sum(!prices$price_order_ok, na.rm = TRUE)
  )
  checks$n_fail <- as.integer(checks$n_fail)
  checks$ok <- checks$n_fail == 0
  checks
}

#' Append check results to a running log
#'
#' Keeping every run's results shows how data quality changes over time,
#' which is useful in its own right (for example, which weeks had the most
#' missing modal prices).
#'
#' @param checks Output of [mp_validate_prices()].
#' @param path CSV file to append to. Created with a header if missing.
#' @param run_at Timestamp recorded for this run.
#' @return `path`, so targets can track the file.
#' @export
mp_log_checks <- function(checks, path = "data/checks/checks_log.csv",
                          run_at = Sys.time()) {
  log <- checks[c("check", "severity", "n_fail", "ok")]
  log <- cbind(
    run_at = format(as.POSIXct(run_at), "%Y-%m-%d %H:%M:%S", tz = "UTC"),
    log
  )
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  exists <- file.exists(path)
  utils::write.table(log, path, sep = ",", row.names = FALSE,
                     col.names = !exists, append = exists)
  path
}

#' Stop if any error-level check failed
#'
#' @param checks Output of [mp_validate_prices()].
#' @return `TRUE` invisibly when every error-level check passed.
#' @export
mp_assert_valid <- function(checks) {
  failed <- checks[checks$severity == "error" & !checks$ok, ]
  if (nrow(failed) > 0) {
    stop(
      "Data validation failed: ",
      paste0(failed$check, " (", failed$n_fail, ")", collapse = ", "),
      call. = FALSE
    )
  }
  warned <- checks[checks$severity == "warn" & !checks$ok, ]
  if (nrow(warned) > 0) {
    message(
      "Validation warnings: ",
      paste0(warned$check, " (", warned$n_fail, ")", collapse = ", ")
    )
  }
  invisible(TRUE)
}

#' Drop records that cannot be stored
#'
#' A record with no state, market, commodity or date cannot be matched to
#' a market or a day, and one dated after tomorrow cannot be real.
#' [mp_validate_prices()] counts them (`no_missing_keys`,
#' `no_future_dates`); this drops them so the rest of the day's records are
#' saved.
#'
#' @param prices Output of [mp_clean_prices()].
#' @param today Reference date for the future-date check.
#' @return `prices` without those records.
#' @export
mp_drop_invalid <- function(prices, today = Sys.Date()) {
  keep <- stats::complete.cases(prices[c("state", "market", "commodity", "arrival_date")]) &
    !(prices$arrival_date > today + 1)
  prices[keep %in% TRUE, ]
}
