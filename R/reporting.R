#' How many markets are reporting, against usual
#'
#' MandiPulse sees only the markets that report to Agmarknet, and how many
#' report changes from week to week. For each crop and state, and for each
#' crop across India, this counts the markets with a real, fresh price
#' (not gap-filled and not a repeat, see [mp_weekly_series()]) in the
#' latest `recent` weeks, and compares it with the usual count: the median,
#' over the year before, of the markets reporting in each `recent`-week
#' window. A share well below 1 means the screen sees fewer markets than
#' usual. Markets that never report to Agmarknet are not counted anywhere.
#'
#' @param weekly Output of [mp_weekly_series()] for all-India markets.
#' @param info The `info` table of [mp_india_daily()].
#' @param as_of Latest week to count (the latest in `weekly` if `NULL`).
#' @param recent Weeks in each count.
#' @return One row per crop and state, with `state = "All India"` rows
#'   first: `markets_recent`, `markets_usual`, `share`,
#'   `markets_seen_year` (markets with any real price in the past year) and
#'   `last_report` (the latest week with a fresh price from any of them).
#' @export
mp_reporting_coverage <- function(weekly, info, as_of = NULL, recent = 4) {
  empty <- tibble::tibble(commodity = character(), state = character(),
                          markets_recent = integer(), markets_usual = numeric(),
                          share = numeric(), markets_seen_year = integer(),
                          last_report = as.Date(character()))
  if (nrow(weekly) == 0) return(empty)
  if (is.null(as_of)) as_of <- max(weekly$week)
  fresh <- weekly[!(weekly$filled %in% TRUE) & !(weekly$repeated %in% TRUE) & !is.na(weekly$value) &
                    weekly$week <= as_of, c("series_id", "week")]
  fresh$commodity <- info$commodity[match(fresh$series_id, info$series_id)]
  fresh$state <- info$state[match(fresh$series_id, info$series_id)]
  w <- fresh[fresh$week > as_of - 7 * (52 + recent), ]
  w <- w[!is.na(w$commodity), ]
  ends <- as_of - 7 * (0:52)
  count <- function(x) {
    vapply(ends, function(e) length(unique(x$series_id[x$week <= e & x$week > e - 7 * recent])),
           numeric(1))
  }
  one <- function(x, crop, state) {
    n <- count(x)
    all_weeks <- fresh$week[fresh$commodity %in% crop & (state == "All India" | fresh$state %in% state)]
    tibble::tibble(commodity = crop, state = state, markets_recent = as.integer(n[1]),
                   markets_usual = stats::median(n[-seq_len(recent)]),
                   share = if (stats::median(n[-seq_len(recent)]) > 0)
                     n[1] / stats::median(n[-seq_len(recent)]) else NA_real_,
                   markets_seen_year = length(unique(x$series_id[x$week > as_of - 364])),
                   last_report = if (length(all_weeks)) max(all_weeks) else as.Date(NA))
  }
  rows <- list()
  for (crop in sort(unique(w$commodity))) {
    x <- w[w$commodity == crop, ]
    rows[[length(rows) + 1]] <- one(x, crop, "All India")
    for (st in sort(unique(x$state))) rows[[length(rows) + 1]] <- one(x[x$state == st, ], crop, st)
  }
  dplyr::bind_rows(rows)
}
