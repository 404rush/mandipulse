#' Which markets lead which: price spillovers within each commodity
#'
#' For every pair of markets trading the same commodity, using weekly
#' changes in seasonally adjusted log prices (each market's own pattern
#' from [mp_seasonal_profile()] is removed first, so a shared monsoon peak
#' does not count as a link):
#'
#' * **Cross-correlation** of the two markets' weekly changes at lags
#'   `-max_lag` to `max_lag`. `best_lag` > 0 means market A's changes come
#'   first; `corr_same_week` is the lag-0 correlation.
#' * **Granger tests** in both directions: does A's recent history improve
#'   a regression of B's change on B's own recent changes, and vice versa?
#'   P-values are adjusted for the number of tests (Benjamini-Hochberg).
#' * **Pass-through**: the summed effect of A's changes this week and over
#'   the previous four weeks on B's change, from one regression. 0.6 means
#'   about 60% of a price change at A shows up at B within a month.
#'
#' Only weeks where both markets actually reported are used; interpolated
#' weeks are left out because they would create artificial smoothness.
#'
#' @param weekly Output of [mp_weekly_series()].
#' @param panel Output of [mp_load_panel()].
#' @param max_lag Largest lag, in weeks, for the cross-correlation.
#' @param granger_lags Lags used in the Granger tests.
#' @param since,until Period to analyse.
#' @param alpha Significance level for the `leader` label.
#' @return One row per pair of markets.
#' @export
mp_spillovers <- function(weekly, panel, max_lag = 6, granger_lags = 2,
                          since = "2008-01-01", until = NULL, alpha = 0.05) {
  ch <- seasonal_changes(weekly, since, until)
  if (is.null(ch)) return(empty_spillovers())
  dm <- ch$dchange

  rows <- list()
  for (com in unique(panel$commodity)) {
    ids <- intersect(panel$series_id[panel$commodity == com], colnames(dm))
    if (length(ids) < 2) next
    for (pair in utils::combn(ids, 2, simplify = FALSE)) {
      a <- dm[, pair[1]]
      b <- dm[, pair[2]]
      both <- !is.na(a) & !is.na(b)
      if (sum(both) < 60) next
      lags <- -max_lag:max_lag
      cc <- vapply(lags, function(k) lagged_cor(a, b, k), numeric(1))
      best <- which.max(cc)
      rows[[length(rows) + 1]] <- tibble::tibble(
        commodity = com,
        market_a = pair[1],
        market_b = pair[2],
        n_weeks = sum(both),
        corr_same_week = cc[lags == 0],
        best_lag = lags[best],
        corr_best = cc[best],
        granger_p_a_to_b = granger_p(a, b, granger_lags),
        granger_p_b_to_a = granger_p(b, a, granger_lags),
        pass_through_a_to_b = pass_through(a, b, 4),
        pass_through_b_to_a = pass_through(b, a, 4)
      )
    }
  }
  out <- dplyr::bind_rows(rows)
  if (nrow(out) == 0) return(empty_spillovers())

  p <- stats::p.adjust(c(out$granger_p_a_to_b, out$granger_p_b_to_a), method = "BH")
  out$granger_q_a_to_b <- p[seq_len(nrow(out))]
  out$granger_q_b_to_a <- p[-seq_len(nrow(out))]
  ab <- out$granger_q_a_to_b < alpha
  ba <- out$granger_q_b_to_a < alpha
  out$leader <- ifelse(ab & ba, "two-way",
                ifelse(ab, out$market_a, ifelse(ba, out$market_b, "none")))
  out
}

#' Markets likely to feel a shock next
#'
#' Combines this week's signals with the spillover table: for every market
#' currently on watch or alert that significantly leads others (one-way, in
#' [mp_spillovers()]), lists the markets that usually follow it, how much of
#' a move typically reaches them within a month, and where those followers
#' stand now.
#'
#' @param latest Output of [mp_latest_status()].
#' @param spillovers Output of [mp_spillovers()].
#' @param max_age Readings older than this many weeks are ignored.
#' @return One row per source and follower market.
#' @export
mp_ripple_watch <- function(latest, spillovers, max_age = 2) {
  src <- latest[latest$signal %in% c("watch", "alert") &
                  latest$weeks_since_data <= max_age & latest$status %in% "ok", ]
  empty <- tibble::tibble(
    commodity = character(), source = character(), source_signal = character(),
    source_direction = character(), source_pct_vs_norm = numeric(),
    follower = character(), lag_weeks = integer(), pass_through = numeric(),
    follower_pct_vs_norm = numeric()
  )
  if (nrow(src) == 0 || nrow(spillovers) == 0) return(empty)
  one_way <- spillovers[spillovers$leader %in% c(spillovers$market_a, spillovers$market_b), ]
  rows <- list()
  for (i in seq_len(nrow(src))) {
    s <- src[i, ]
    as_a <- one_way[one_way$leader == s$series_id & one_way$market_a == s$series_id, ]
    as_b <- one_way[one_way$leader == s$series_id & one_way$market_b == s$series_id, ]
    links <- rbind(
      data.frame(follower = as_a$market_b, lag = pmax(as_a$best_lag, 0L),
                 pt = as_a$pass_through_a_to_b),
      data.frame(follower = as_b$market_a, lag = pmax(-as_b$best_lag, 0L),
                 pt = as_b$pass_through_b_to_a)
    )
    for (k in seq_len(nrow(links))) {
      f <- latest[latest$series_id == links$follower[k], ]
      rows[[length(rows) + 1]] <- tibble::tibble(
        commodity = s$commodity, source = s$series_id, source_signal = s$signal,
        source_direction = s$direction, source_pct_vs_norm = s$pct_vs_norm,
        follower = links$follower[k], lag_weeks = as.integer(links$lag[k]),
        pass_through = links$pt[k],
        follower_pct_vs_norm = if (nrow(f) == 1) f$pct_vs_norm else NA_real_
      )
    }
  }
  if (length(rows) == 0) return(empty)
  dplyr::bind_rows(rows)
}

# Weekly changes of seasonally adjusted log prices, one column per series.
seasonal_changes <- function(weekly, since = NULL, until = NULL) {
  ids <- sort(unique(weekly$series_id))
  weeks <- seq(min(weekly$week), max(weekly$week), by = 7)
  dm <- matrix(NA_real_, length(weeks), length(ids), dimnames = list(NULL, ids))
  for (id in ids) {
    s <- weekly[weekly$series_id == id, ]
    prof <- mp_seasonal_profile(s$week, s$value)
    if (is.null(prof)) next
    d <- log(s$value) - prof[iso_week(s$week)]
    d[s$filled %in% TRUE] <- NA
    dm[match(s$week, weeks), id] <- d
  }
  keep <- rep(TRUE, length(weeks))
  if (!is.null(since)) keep <- keep & weeks >= as.Date(since)
  if (!is.null(until)) keep <- keep & weeks <= as.Date(until)
  if (!any(colSums(!is.na(dm[keep, , drop = FALSE])) > 0)) return(NULL)
  dchange <- rbind(NA, diff(dm))
  list(weeks = weeks[keep], dchange = dchange[keep, , drop = FALSE])
}

# Correlation of a[t - k] with b[t]: positive k means a comes first.
lagged_cor <- function(a, b, k) {
  n <- length(a)
  if (k >= 0) {
    x <- a[seq_len(n - k)]
    y <- b[(1 + k):n]
  } else {
    x <- a[(1 - k):n]
    y <- b[seq_len(n + k)]
  }
  ok <- !is.na(x) & !is.na(y)
  if (sum(ok) < 30) return(NA_real_)
  stats::cor(x[ok], y[ok])
}

lag_matrix <- function(x, lags) {
  n <- length(x)
  vapply(lags, function(k) c(rep(NA, k), x)[seq_len(n)], numeric(n))
}

# P-value that x's past helps predict y beyond y's own past.
granger_p <- function(x, y, p) {
  ylag <- lag_matrix(y, seq_len(p))
  xlag <- lag_matrix(x, seq_len(p))
  df <- data.frame(y = y, ylag = ylag, xlag = xlag)
  df <- df[stats::complete.cases(df), ]
  if (nrow(df) < 30 + 2 * p) return(NA_real_)
  ycols <- grep("^ylag", names(df), value = TRUE)
  restricted <- stats::lm(stats::reformulate(ycols, "y"), data = df)
  full <- stats::lm(y ~ ., data = df)
  stats::anova(restricted, full)[["Pr(>F)"]][2]
}

# Summed coefficients of x at lags 0..k in a regression of y on them.
pass_through <- function(x, y, k) {
  df <- data.frame(y = y, x = lag_matrix(x, 0:k))
  df <- df[stats::complete.cases(df), ]
  if (nrow(df) < 30 + k) return(NA_real_)
  sum(stats::coef(stats::lm(y ~ ., data = df))[-1])
}

empty_spillovers <- function() {
  tibble::tibble(
    commodity = character(), market_a = character(), market_b = character(),
    n_weeks = integer(), corr_same_week = numeric(), best_lag = integer(),
    corr_best = numeric(), granger_p_a_to_b = numeric(), granger_p_b_to_a = numeric(),
    pass_through_a_to_b = numeric(), pass_through_b_to_a = numeric(),
    granger_q_a_to_b = numeric(), granger_q_b_to_a = numeric(), leader = character()
  )
}

#' Do the spillover links hold over time?
#'
#' Refits [mp_spillovers()] on rolling windows (`window` years long,
#' starting every `step` years from `start`) and, for each pair of markets
#' and each direction, counts the windows in which the Granger test found
#' a link (adjusted p-value below `alpha`). A link is **stable** if it shows
#' in at least `min_share` of the windows, including the latest one.
#' Links found once on the whole history can come from a single period;
#' this keeps only the ones that keep coming back.
#'
#' @param weekly Output of [mp_weekly_series()].
#' @param panel Output of [mp_load_panel()].
#' @param start First window start.
#' @param window,step Window length and step, in years.
#' @param alpha Significance level for a link in one window.
#' @param min_share Share of windows a stable link needs.
#' @return One row per commodity, `from` and `to` market: `windows`,
#'   `windows_linked`, `share`, `in_latest`, `pass_through_median`,
#'   `pass_through_low`, `pass_through_high` (range over the windows with a
#'   link) and `stable`. Attribute `windows` lists the windows used.
#' @export
mp_spillover_stability <- function(weekly, panel, start = "2008-01-01", window = 6, step = 2,
                                   alpha = 0.05, min_share = 2 / 3) {
  last <- max(weekly$week)
  from <- as.Date(start)
  starts <- seq(from, last, by = paste(step, "years"))
  ends <- starts + round(365.25 * window) - 1
  keep <- ends <= last + 365
  starts <- starts[keep]
  ends <- pmin(ends[keep], last)
  starts <- starts[as.numeric(ends - starts) >= 365.25 * window * 0.8]
  ends <- ends[seq_along(starts)]
  if (length(starts) == 0) stop("Too little history for one window.", call. = FALSE)
  runs <- lapply(seq_along(starts), function(i) {
    s <- mp_spillovers(weekly, panel, since = starts[i], until = ends[i])
    if (nrow(s) == 0) return(NULL)
    both <- rbind(
      data.frame(commodity = s$commodity, from = s$market_a, to = s$market_b,
                 q = s$granger_q_a_to_b, pass = s$pass_through_a_to_b),
      data.frame(commodity = s$commodity, from = s$market_b, to = s$market_a,
                 q = s$granger_q_b_to_a, pass = s$pass_through_b_to_a)
    )
    both$window <- i
    both
  })
  r <- do.call(rbind, runs)
  r$linked <- !is.na(r$q) & r$q < alpha
  latest <- max(r$window)
  out <- r |>
    dplyr::group_by(.data$commodity, .data$from, .data$to) |>
    dplyr::summarise(
      windows = dplyr::n(),
      windows_linked = sum(.data$linked),
      in_latest = any(.data$linked & .data$window == latest),
      pass_through_median = linked_stat(.data$pass, .data$linked, stats::median),
      pass_through_low = linked_stat(.data$pass, .data$linked, min),
      pass_through_high = linked_stat(.data$pass, .data$linked, max),
      .groups = "drop"
    )
  out$share <- out$windows_linked / out$windows
  out$stable <- out$share >= min_share & out$in_latest
  out <- out[c("commodity", "from", "to", "windows", "windows_linked", "share", "in_latest",
               "pass_through_median", "pass_through_low", "pass_through_high", "stable")]
  attr(out, "windows") <- data.frame(window = seq_along(starts), from = starts, to = ends)
  out[order(out$commodity, -out$share), ]
}

# A summary of `x` over the linked windows, or NA if none has a value.
linked_stat <- function(x, linked, f) {
  v <- x[linked & !is.na(x)]
  if (length(v) == 0) NA_real_ else f(v)
}

#' Keep only the links that hold over time
#'
#' Relabels the `leader` column of [mp_spillovers()] output so that a link
#' counts only if [mp_spillover_stability()] calls it stable in that
#' direction: a two-way link with one stable direction becomes one-way, and
#' a link with no stable direction becomes `"none"`.
#'
#' @param spillovers Output of [mp_spillovers()].
#' @param stability Output of [mp_spillover_stability()].
#' @return `spillovers` with `leader` relabelled.
#' @export
mp_stable_spillovers <- function(spillovers, stability) {
  ok <- paste(stability$from, stability$to)[stability$stable %in% TRUE]
  ab <- paste(spillovers$market_a, spillovers$market_b) %in% ok
  ba <- paste(spillovers$market_b, spillovers$market_a) %in% ok
  spillovers$leader <- ifelse(ab & ba, "two-way",
                       ifelse(ab, spillovers$market_a, ifelse(ba, spillovers$market_b, "none")))
  spillovers
}
