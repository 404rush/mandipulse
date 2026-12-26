#' A data-quality score for each market
#'
#' How far to trust a market's readings, from its own reporting over the
#' last `weeks` weeks:
#'
#' * `coverage`: share of those weeks with a real reported price (not
#'   missing, not gap-filled);
#' * `repeated_share`: share of reported weeks that only repeat the last
#'   price ([mp_weekly_series()], `max_repeat`);
#' * `outlier_share`: share of reported weeks far from both neighbours
#'   (`implausible`).
#'
#' `score = 100 x coverage x (1 - repeated_share) x (1 - outlier_share)`,
#' graded A (80 or more), B (50 to 79) or C (under 50). Records dropped
#' before the weekly series as impossible prices are counted separately
#' (`dropped_records`, from [mp_data_quality()]) and do not enter the
#' score, because they are already left out.
#'
#' @param weekly Weekly series from [mp_weekly_series()] with `filled`,
#'   `implausible` and `repeated`.
#' @param info `series_id`, `commodity`, `state` and `market` of each
#'   series.
#' @param data_quality Optional output of [mp_data_quality()].
#' @param as_of Last week to count (default: the latest week in `weekly`).
#' @param weeks Weeks to look back.
#' @return One row per series: `series_id`, `weeks_reported`, `coverage`,
#'   `repeated_share`, `outlier_share`, `dropped_records`, `score` and
#'   `grade`.
#' @export
mp_quality_score <- function(weekly, info, data_quality = NULL, as_of = NULL, weeks = 52) {
  if (is.null(as_of)) as_of <- max(weekly$week)
  start <- as.Date(as_of) - 7L * (weeks - 1L)
  w <- weekly[weekly$week >= start & weekly$week <= as.Date(as_of), ]
  flag <- function(x) if (is.null(x)) rep(FALSE, nrow(w)) else x %in% TRUE
  w$real <- !is.na(w$value) & !flag(w$filled)
  w$rep <- w$real & flag(w$repeated)
  w$odd <- w$real & flag(w$implausible)
  s <- w |>
    dplyr::group_by(.data$series_id) |>
    dplyr::summarise(weeks_reported = sum(.data$real), repeated = sum(.data$rep),
                     odd = sum(.data$odd), .groups = "drop")
  out <- tibble::tibble(series_id = unique(info$series_id))
  out <- dplyr::left_join(out, s, by = "series_id")
  out$weeks_reported[is.na(out$weeks_reported)] <- 0L
  out$coverage <- out$weeks_reported / weeks
  out$repeated_share <- ifelse(out$weeks_reported > 0, out$repeated / out$weeks_reported, NA_real_)
  out$outlier_share <- ifelse(out$weeks_reported > 0, out$odd / out$weeks_reported, NA_real_)
  out$dropped_records <- 0L
  if (!is.null(data_quality) && nrow(data_quality) > 0) {
    dq <- data_quality[data_quality$rule == "impossible_price", ]
    i <- info[match(out$series_id, info$series_id), ]
    key <- function(c, s, m) paste(tolower(c), tolower(s), tolower(m))
    n <- tapply(dq$n, key(dq$commodity, dq$state, dq$market), sum)
    hit <- n[key(i$commodity, i$state, i$market)]
    out$dropped_records <- as.integer(unname(ifelse(is.na(hit), 0L, hit)))
  }
  out$score <- round(100 * out$coverage * (1 - dplyr::coalesce(out$repeated_share, 0)) *
                       (1 - dplyr::coalesce(out$outlier_share, 0)))
  out$grade <- ifelse(out$score >= 80, "A", ifelse(out$score >= 50, "B", "C"))
  out[c("series_id", "weeks_reported", "coverage", "repeated_share", "outlier_share",
        "dropped_records", "score", "grade")]
}
