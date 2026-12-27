#' Price rises found by a fixed rule
#'
#' The 9 crises in [mp_known_events()] were chosen by hand and used while
#' the alert thresholds were set, so catching them proves little. This
#' finds price rises with a rule fixed in advance, with no reference to the
#' alert method: a market's real weekly price at least `rise` above its real
#' price `weeks` weeks earlier. A rise less than `gap` weeks after the
#' previous one in the same market belongs to it.
#'
#' Many such rises are prices recovering from a glut back to normal. So
#' each rise also gets `vs_usual`, the price against the median real price
#' in the same calendar month of the three years before (at least two of
#' them with data), and is a `spike` when that is at least `high`. This is
#' a plain seasonal comparison, separate from the z-scores of
#' [mp_detect_shocks()]. Only earlier years are used, as they would have
#' been at the time.
#'
#' @param weekly Output of [mp_weekly_series()]. Gap-filled weeks are
#'   ignored.
#' @param rise Smallest rise, as a share (0.3 is 30%).
#' @param weeks Weeks over which the rise is measured.
#' @param gap Weeks after a rise before a new one can start in the same
#'   market.
#' @param high How far above the usual price for the month a rise must end
#'   to be a `spike`, as a share.
#' @param since First week an event can start.
#' @return A tibble with `series_id`, `start` (the week the rule is first
#'   met), `rise` (as a share), `vs_usual` (as a share) and `spike`.
#' @export
mp_objective_events <- function(weekly, rise = 0.30, weeks = 4, gap = 13, high = 0.30,
                                since = "2008-01-01") {
  empty <- tibble::tibble(series_id = character(), start = as.Date(character()),
                          rise = numeric(), vs_usual = numeric(), spike = logical())
  if (nrow(weekly) == 0) return(empty)
  w <- weekly[!(weekly$filled %in% TRUE) & !is.na(weekly$value) & weekly$value > 0, ]
  out <- lapply(split(w, w$series_id), function(s) {
    s <- s[order(s$week), ]
    past <- s$value[match(s$week - 7 * weeks, s$week)]
    ch <- log(s$value / past)
    month <- as.integer(format(s$week, "%m"))
    year <- as.integer(format(s$week, "%Y"))
    ev <- integer()
    last <- as.Date(-Inf)
    for (i in which(!is.na(ch) & ch >= log1p(rise) & s$week >= as.Date(since))) {
      if (as.numeric(s$week[i] - last) / 7 < gap) next
      ev <- c(ev, i)
      last <- s$week[i]
    }
    if (length(ev) == 0) return(NULL)
    vs_usual <- vapply(ev, function(i) {
      ref <- month == month[i] & year < year[i] & year >= year[i] - 3
      if (length(unique(year[ref])) < 2) return(NA_real_)
      s$value[i] / stats::median(s$value[ref]) - 1
    }, numeric(1))
    tibble::tibble(series_id = s$series_id[1], start = s$week[ev], rise = exp(ch[ev]) - 1,
                   vs_usual = vs_usual, spike = !is.na(vs_usual) & vs_usual >= high)
  })
  out <- dplyr::bind_rows(out)
  if (nrow(out) == 0) empty else out[order(out$start, out$series_id), ]
}

#' Would the alerts have caught rises nobody picked?
#'
#' Scores the real-time alert history (`mp_detect_shocks(realtime = TRUE)`)
#' on the rises from [mp_objective_events()]. A rise counts as caught at a
#' level when an upward signal at that level or above is shown from
#' `before` weeks before it starts to `after` weeks after. Rises inside a
#' known crisis window (from two weeks before it to its end) are marked, so
#' the results can leave them out: those were seen while the thresholds were
#' set.
#'
#' Rises are split by period: `2008-2018` (when the forecast model was
#' chosen), `2019 to freeze` and `after freeze` ([mp_frozen_on()]). Only
#' the last is a test on data that could not have shaped the rules.
#'
#' @param events Output of [mp_objective_events()].
#' @param shocks Output of `mp_detect_shocks(realtime = TRUE)` for the same
#'   series.
#' @param panel Output of [mp_load_panel()].
#' @param known Output of [mp_known_events()].
#' @param before,after Weeks around the start in which a signal counts.
#' @param frozen_on Freeze date.
#' @return A list of two tibbles. `events`: each rise with `commodity`,
#'   `known_crisis`, `period`, `caught_watch`, `caught_alert` and
#'   `weeks_to_alert` (weeks from the start to the first alert in the
#'   window; negative is before). `summary`: one row per definition
#'   (`all rises` or `spikes`), set (`all` or `outside known
#'   crises`), period (including `all periods`) and level: `events`,
#'   `scored` (rises in weeks the alert history covers), `caught` (share),
#'   `median_weeks` and `alarm_share`, the share of alarm episodes at that
#'   level that start within the window of a rise of that definition
#'   (`all rises` or `spikes`).
#' @export
mp_objective_check <- function(events, shocks, panel, known = mp_known_events(),
                               before = 4, after = 4, frozen_on = mp_frozen_on()) {
  s <- shocks[shocks$status %in% "ok" & !is.na(shocks$z), ]
  s <- s[order(s$series_id, s$week), ]
  up <- s$direction %in% "spike"
  level <- ifelse(up & s$signal %in% "alert", 2L, ifelse(up & s$signal %in% c("watch", "alert"), 1L, 0L))
  ev <- events
  ev$commodity <- panel$commodity[match(ev$series_id, panel$series_id)]
  ev$known_crisis <- vapply(seq_len(nrow(ev)), function(i) {
    k <- known[known$commodity == ev$commodity[i], ]
    any(ev$start[i] >= k$from - 14 & ev$start[i] <= k$to)
  }, logical(1))
  ev$period <- ifelse(ev$start >= frozen_on, "after freeze",
                      ifelse(ev$start >= as.Date("2019-01-01"), "2019 to freeze", "2008-2018"))
  win <- lapply(seq_len(nrow(ev)), function(i) {
    which(s$series_id == ev$series_id[i] & s$week >= ev$start[i] - 7 * before &
            s$week <= ev$start[i] + 7 * after)
  })
  ev$scored <- vapply(win, function(ix) length(ix) > 0, logical(1))
  ev$caught_watch <- vapply(win, function(ix) any(level[ix] >= 1L), logical(1))
  ev$caught_alert <- vapply(win, function(ix) any(level[ix] >= 2L), logical(1))
  ev$weeks_to_alert <- vapply(seq_len(nrow(ev)), function(i) {
    ix <- win[[i]][level[win[[i]]] >= 2L]
    if (length(ix) == 0) NA_real_ else as.numeric(s$week[ix[1]] - ev$start[i]) / 7
  }, numeric(1))
  ev$caught_watch[!ev$scored] <- NA
  ev$caught_alert[!ev$scored] <- NA

  # Alarm episodes: the first week of each run of signals at a level.
  starts <- function(lv) {
    flag <- level >= lv
    same <- c(FALSE, s$series_id[-1] == s$series_id[-nrow(s)])
    which(flag & !(c(FALSE, flag[-length(flag)]) & same))
  }
  near_event <- function(ix, e) {
    if (length(ix) == 0 || nrow(e) == 0) return(rep(FALSE, length(ix)))
    vapply(ix, function(j) {
      d <- as.numeric(e$start[e$series_id == s$series_id[j]] - s$week[j]) / 7
      any(d >= -after & d <= before)
    }, logical(1))
  }

  rows <- list()
  defs <- list(`all rises` = rep(TRUE, nrow(ev)), spikes = ev$spike %in% TRUE)
  sets <- list(all = rep(TRUE, nrow(ev)), `outside known crises` = !ev$known_crisis)
  periods <- c("all periods", "2008-2018", "2019 to freeze", "after freeze")
  for (d in names(defs)) for (st in names(sets)) for (p in periods) for (lv in c("watch", "alert")) {
    keep <- defs[[d]] & sets[[st]] & (p == "all periods" | ev$period == p)
    e <- ev[keep, ]
    sc <- e[e$scored, ]
    caught <- if (lv == "watch") sc$caught_watch else sc$caught_alert
    ep <- starts(if (lv == "watch") 1L else 2L)
    in_p <- if (p == "all periods") rep(TRUE, length(ep)) else
      ifelse(s$week[ep] >= frozen_on, "after freeze",
             ifelse(s$week[ep] >= as.Date("2019-01-01"), "2019 to freeze", "2008-2018")) == p
    ep <- ep[in_p & s$week[ep] >= min(c(ev$start, as.Date("2008-01-01")))]
    if (st == "outside known crises" && length(ep)) {
      inside <- vapply(ep, function(j) {
        k <- known[known$commodity == panel$commodity[match(s$series_id[j], panel$series_id)], ]
        any(s$week[j] >= k$from - 14 & s$week[j] <= k$to)
      }, logical(1))
      ep <- ep[!inside]
    }
    rows[[length(rows) + 1]] <- tibble::tibble(
      definition = d, set = st, period = p, level = lv, events = nrow(e), scored = nrow(sc),
      caught = if (nrow(sc)) mean(caught) else NA_real_,
      median_weeks = if (lv == "alert" && any(!is.na(sc$weeks_to_alert)))
        stats::median(sc$weeks_to_alert, na.rm = TRUE) else NA_real_,
      alarm_episodes = length(ep),
      alarm_share = if (length(ep)) mean(near_event(ep, e)) else NA_real_
    )
  }
  list(events = ev, summary = dplyr::bind_rows(rows))
}
