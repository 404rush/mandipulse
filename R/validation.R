#' Out-of-sample check of the spike thresholds
#'
#' [mp_event_check()] scores thresholds on the same 9 crises they were
#' chosen with. This function asks the honest question: if the threshold
#' had been chosen without a crisis, would it have caught that crisis?
#'
#' For each threshold it reports, on all crises:
#'
#' * `recall`: the share of market-level crisis cases that reach it.
#' * `precision`: the share of alarm episodes (runs of weeks at or above it)
#'   that start inside a known crisis window, from two weeks before a crisis
#'   to its end. The list of crises is short and leaves out smaller real
#'   spikes, so this is a lower bound.
#' * `f1`: the harmonic mean of the two.
#'
#' Then, leaving out one crisis at a time, it picks the threshold with the
#' best F1 on the other crises (their alarms outside known windows count as
#' false) and checks whether that threshold catches the crisis left out.
#'
#' @inheritParams mp_event_check
#' @return A list of two tibbles: `thresholds` (one row per threshold) and
#'   `leave_one_out` (one row per crisis: the threshold picked without it,
#'   its cases, the share caught and the median delay).
#' @export
mp_event_validation <- function(shocks, panel, events = mp_known_events(),
                                thresholds = seq(1.5, 3, by = 0.25),
                                min_pct = 0.15, since = "2008-01-01") {
  s <- shocks[shocks$status %in% "ok" & !is.na(shocks$z) &
                shocks$week >= as.Date(since), ]
  s <- s[order(s$series_id, s$week), ]
  s$commodity <- panel$commodity[match(s$series_id, panel$series_id)]
  # For each week: which crisis (if any) it belongs to.
  ev_of <- rep(NA_integer_, nrow(s))
  for (i in seq_len(nrow(events))) {
    e <- events[i, ]
    during <- s$commodity == e$commodity & s$week >= e$from - 14 & s$week <= e$to
    ev_of[during & is.na(ev_of)] <- i
  }
  big <- s$pct_vs_norm >= min_pct

  score <- function(th, use) {
    flag <- s$z >= th & big
    # Episode starts: first flagged week of a run, within one series.
    prev <- c(FALSE, flag[-length(flag)]) & c(FALSE, s$series_id[-1] == s$series_id[-nrow(s)])
    start <- flag & !prev
    in_use <- !is.na(ev_of) & ev_of %in% use
    precision <- if (sum(start) == 0) NA_real_ else mean(in_use[start])
    cases <- split(which(in_use), paste(ev_of[in_use], s$series_id[in_use]))
    caught <- vapply(cases, function(ix) any(flag[ix]), logical(1))
    recall <- if (length(cases) == 0) NA_real_ else mean(caught)
    f1 <- if (is.na(precision) || is.na(recall) || precision + recall == 0) NA_real_ else
      2 * precision * recall / (precision + recall)
    list(precision = precision, recall = recall, f1 = f1, cases = length(cases),
         episodes = sum(start))
  }

  all_ev <- seq_len(nrow(events))
  rows <- lapply(thresholds, function(th) {
    r <- score(th, all_ev)
    tibble::tibble(z_threshold = th, cases = r$cases, alarm_episodes = r$episodes,
                   recall = r$recall, precision = r$precision, f1 = r$f1)
  })

  loo <- lapply(all_ev, function(i) {
    f1 <- vapply(thresholds, function(th) score(th, setdiff(all_ev, i))$f1, numeric(1))
    th <- thresholds[which.max(f1)]
    ix <- which(ev_of == i)
    cases <- split(ix, s$series_id[ix])
    flag <- s$z >= th & big
    caught <- vapply(cases, function(c) any(flag[c]), logical(1))
    delay <- vapply(cases, function(c) {
      f <- c[flag[c]]
      if (length(f) == 0) NA_real_ else as.numeric(s$week[f[1]] - events$from[i]) / 7
    }, numeric(1))
    tibble::tibble(
      event = events$note[i], commodity = events$commodity[i],
      threshold_chosen_without_it = th, cases = length(cases),
      share_caught = if (length(cases)) mean(caught) else NA_real_,
      median_weeks_after_start = if (any(!is.na(delay))) stats::median(delay, na.rm = TRUE) else NA_real_
    )
  })
  list(thresholds = dplyr::bind_rows(rows), leave_one_out = dplyr::bind_rows(loo))
}

#' Do arrival shortfalls warn of price spikes?
#'
#' When fewer tonnes than normal reach a market, prices often rise. This
#' checks, on the full history of every panel market that has both
#' series, whether a shortfall (arrivals on watch or alert, downward) is
#' followed by a price spike (watch or alert, upward) more often than
#' chance:
#'
#' * `shortfall_starts`: how many shortfall episodes began.
#' * `spike_after_shortfall`: the share of them followed by the start of a
#'   price spike within `horizon` weeks.
#' * `spike_base_rate`: the share of all weeks followed by a spike start
#'   within `horizon` weeks, whatever arrivals did.
#' * `lift`: the ratio of the two. Above 1, a shortfall is a useful warning.
#' * `median_lead_weeks`: for spikes that followed a shortfall, how many
#'   weeks earlier the shortfall began.
#'
#' Weeks already in a price spike are left out, so a shortfall that comes
#' after prices have jumped does not count as a warning.
#'
#' @param price_shocks,arrival_shocks Outputs of [mp_detect_shocks()] for
#'   prices and arrivals (arrivals with labels `glut` and `shortfall`).
#' @param panel Output of [mp_load_panel()].
#' @param horizon Weeks to look ahead.
#' @return One row per commodity and one for all.
#' @export
mp_arrival_check <- function(price_shocks, arrival_shocks, panel, horizon = 8) {
  p <- price_shocks[c("series_id", "week", "signal", "direction")]
  a <- arrival_shocks[c("series_id", "week", "signal", "direction")]
  names(a)[3:4] <- c("a_signal", "a_direction")
  x <- dplyr::inner_join(p, a, by = c("series_id", "week"))
  x <- x[!is.na(x$signal) & !is.na(x$a_signal), ]
  x <- x[order(x$series_id, x$week), ]
  x$commodity <- panel$commodity[match(x$series_id, panel$series_id)]
  empty <- tibble::tibble(commodity = character(), markets = integer(),
                          shortfall_starts = integer(), spike_after_shortfall = numeric(),
                          spike_base_rate = numeric(), lift = numeric(),
                          median_lead_weeks = numeric())
  if (nrow(x) == 0) return(empty)

  per_series <- lapply(split(x, x$series_id), function(s) {
    n <- nrow(s)
    # Weekly rows only count when consecutive.
    spike <- s$direction %in% "spike"
    short <- s$a_direction %in% "shortfall"
    spike_start <- spike & !c(FALSE, spike[-n])
    short_start <- short & !c(FALSE, short[-n])
    gap_ok <- c(TRUE, diff(s$week) == 7)
    weeks_to_spike <- rep(NA_real_, n)
    nxt <- NA_integer_
    for (t in n:1) {
      if (spike_start[t]) nxt <- t
      if (!is.na(nxt) && nxt > t) weeks_to_spike[t] <- as.numeric(s$week[nxt] - s$week[t]) / 7
    }
    warned <- !is.na(weeks_to_spike) & weeks_to_spike <= horizon
    eligible <- !spike & gap_ok
    tibble::tibble(commodity = s$commodity[1], series_id = s$series_id[1],
                   short_start = short_start & eligible, warned = warned,
                   eligible = eligible, lead = weeks_to_spike)
  })
  all_rows <- dplyr::bind_rows(per_series)
  summarise_part <- function(d, label) {
    ss <- d$short_start
    tibble::tibble(
      commodity = label,
      markets = dplyr::n_distinct(d$series_id),
      shortfall_starts = sum(ss),
      spike_after_shortfall = if (sum(ss)) mean(d$warned[ss]) else NA_real_,
      spike_base_rate = mean(d$warned[d$eligible]),
      lift = if (sum(ss)) mean(d$warned[ss]) / mean(d$warned[d$eligible]) else NA_real_,
      median_lead_weeks = if (any(ss & d$warned)) stats::median(d$lead[ss & d$warned]) else NA_real_
    )
  }
  out <- lapply(split(all_rows, all_rows$commodity), function(d) summarise_part(d, d$commodity[1]))
  dplyr::bind_rows(c(out, list(summarise_part(all_rows, "All"))))
}
