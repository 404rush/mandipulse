#' Typical seasonal pattern of a weekly series
#'
#' Fits a robust STL decomposition (`stats::stl()`) to the log of the
#' longest unbroken stretch of the series, then averages the seasonal
#' component by ISO week of the year. Robust fitting down-weights past
#' shocks, so a famous spike does not become part of "normal".
#'
#' @param week Week start dates.
#' @param value Weekly values, `NA` where missing.
#' @param min_weeks Shortest unbroken stretch accepted (default three years).
#' @return A numeric vector of 52 log-scale seasonal effects that average to
#'   zero, or `NULL` if there is not enough history. The long-run drift of
#'   the STL trend (log change per week, the median of year-on-year changes
#'   divided by 52) is attached as the `"drift"` attribute.
#' @param max_drift Largest long-run drift allowed, as a yearly factor
#'   (0.2: prices may trend up by at most 20% a year, or down by at most
#'   the same factor, 17%). With only two or three years of history
#'   the drift is mostly noise, and projecting it forward can push the norm
#'   below any price the market has ever had. The 13 panel markets, with
#'   about 20 years each, drift between 3% and 15% a year.
#' @export
mp_seasonal_profile <- function(week, value, min_weeks = 156, max_drift = 0.2) {
  ok <- !is.na(value) & value > 0
  runs <- rle(ok)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1
  # stl() needs more than two full years (n > 2 * 52), whatever min_weeks says.
  good <- which(runs$values & runs$lengths >= max(min_weeks, 2 * 52 + 1))
  if (length(good) == 0) return(NULL)
  best <- good[which.max(runs$lengths[good])]
  idx <- starts[best]:ends[best]

  # One odd series must not stop the whole pipeline: no fit, no profile.
  fit <- tryCatch(
    stats::stl(stats::ts(log(value[idx]), frequency = 52), s.window = "periodic", robust = TRUE),
    error = function(e) NULL
  )
  if (is.null(fit)) return(NULL)
  seasonal <- as.numeric(fit$time.series[, "seasonal"])
  trend <- as.numeric(fit$time.series[, "trend"])
  drift <- stats::median(diff(trend, lag = 52)) / 52
  cap <- log(1 + max_drift) / 52
  drift <- max(-cap, min(cap, drift))
  woy <- iso_week(week[idx])
  prof <- tapply(seasonal, factor(woy, levels = 1:52), stats::median)
  prof <- as.numeric(prof)
  if (anyNA(prof)) {
    known <- which(!is.na(prof))
    prof <- stats::approx(c(known - 52, known, known + 52), rep(prof[known], 3),
                          xout = 1:52)$y
  }
  structure(prof - mean(prof), drift = drift)
}

#' Flag weeks that are far from their seasonal norm
#'
#' For each series and week:
#'
#' 1. **Seasonal pattern** from [mp_seasonal_profile()].
#' 2. **Level**: the median of seasonally adjusted log values over the
#'    previous `level_window` weeks, skipping the latest `level_skip` weeks
#'    so a shock that is building does not raise its own baseline. The
#'    median sits about half a year in the past, so it is moved forward by
#'    the series' long-run drift (see [mp_seasonal_profile()]); otherwise
#'    steady inflation alone would push readings above "normal". Apart from
#'    the seasonal pattern and drift, which summarise the whole history,
#'    only past data is used, so flags are ones that could have been raised
#'    at the time.
#' 3. **Norm** = level + seasonal effect. The **z-score** is the distance
#'    from the norm divided by a robust spread (scaled MAD) of past
#'    distances.
#' 4. A week is `watch` when |z| >= `watch` and the price is at least
#'    `min_pct` away from the norm, and `alert` when |z| >= `alert` as well.
#'    Onion, tomato and potato prices are heavy-tailed, so the textbook
#'    2 and 3 miss most real crises. The defaults (1.5 and 2.25) were
#'    chosen by checking widely reported crises since 2008 with
#'    [mp_event_check()]: watch caught about 80% of market-level cases
#'    about a week in, and alert gives a false alarm roughly once in five
#'    years per market.
#'    The percentage rule stops very stable series from raising alarms over
#'    small moves.
#'
#' When the recent window has too few observations (for example after the
#' gap between CEDA history and live data), the last good level is carried
#' forward, `baseline_age_weeks` counts how old it is and `confidence` drops
#' to "low". The spread also widens with the baseline's age, at a rate
#' learned from how much the series' level normally moves in a year, so an
#' old baseline needs a bigger move before it raises a flag.
#'
#' @param weekly Output of [mp_weekly_series()].
#' @param labels Names for upward and downward shocks. Use
#'   `c(up = "glut", down = "shortfall")` for arrivals.
#' @param min_weeks Passed to [mp_seasonal_profile()].
#' @param level_window,level_skip Baseline window, in weeks.
#' @param min_level_obs Fewest observations for a fresh baseline.
#' @param high_conf_obs Observations needed for "high" confidence.
#' @param watch,alert z-score thresholds (see step 4).
#' @param min_pct Smallest relative distance from the norm that can be
#'   flagged.
#' @param realtime `FALSE` (the default) fits the seasonal pattern, drift and
#'   spread on the whole history: right for this week's reading, which only
#'   has the past behind it, but past weeks are then judged with hindsight.
#'   `TRUE` judges each calendar year with a pattern, drift and spread
#'   fitted only on the years before it, and ignores gap-filled weeks (they
#'   are only known once the next real price arrives). Use it to score
#'   historical alerts honestly; markets need three years of history before
#'   their first scored year.
#' @return `weekly` with `norm_value`, `lower` and `upper` (the watch band),
#'   `pct_vs_norm`, `z`, `signal` (normal, watch or alert), `direction`,
#'   `run_weeks`, `confidence`, `baseline_age_weeks`, `sigma` and `status`.
#' @export
mp_detect_shocks <- function(weekly, labels = c(up = "spike", down = "crash"),
                             min_weeks = 156, level_window = 52, level_skip = 4,
                             min_level_obs = 13, high_conf_obs = 26,
                             watch = 1.5, alert = 2.25, min_pct = 0.15,
                             realtime = FALSE) {
  if (nrow(weekly) == 0) return(empty_shocks(weekly))
  parts <- lapply(split(weekly, weekly$series_id), function(s) {
    s <- s[order(s$week), ]
    run <- function(s, fit_until = NULL) {
      detect_one(s, labels, min_weeks, level_window, level_skip, min_level_obs,
                 high_conf_obs, watch, alert, min_pct, fit_until)
    }
    if (!realtime) return(run(s))
    # Each calendar year is judged with a seasonal pattern, drift and spread
    # fitted only on the years before it.
    yr <- as.integer(format(s$week, "%Y"))
    out <- lapply(sort(unique(yr)), function(y) {
      start <- as.Date(sprintf("%d-01-01", y))
      res <- run(s[s$week < as.Date(sprintf("%d-01-01", y + 1)), ], fit_until = start)
      res[res$week >= start, ]
    })
    out <- dplyr::bind_rows(out)
    # A gap-filled week is only known once the next real price arrives.
    gone <- out$filled %in% TRUE
    out[gone, c("z", "pct_vs_norm")] <- NA_real_
    out$signal[gone] <- NA_character_
    out$direction[gone] <- NA_character_
    out$confidence[gone] <- NA_character_
    out$run_weeks <- run_lengths(out$direction)
    out
  })
  dplyr::bind_rows(parts)
}

run_lengths <- function(direction) {
  run <- integer(length(direction))
  for (t in seq_along(direction)) {
    if (is.na(direction[t])) next
    run[t] <- if (t > 1 && identical(direction[t - 1], direction[t])) run[t - 1] + 1L else 1L
  }
  run
}

detect_one <- function(s, labels, min_weeks, level_window, level_skip,
                       min_level_obs, high_conf_obs, watch, alert, min_pct,
                       fit_until = NULL) {
  n <- nrow(s)
  out <- s
  out$norm_value <- NA_real_
  out$lower <- NA_real_
  out$upper <- NA_real_
  out$pct_vs_norm <- NA_real_
  out$z <- NA_real_
  out$signal <- NA_character_
  out$direction <- NA_character_
  out$run_weeks <- 0L
  out$confidence <- NA_character_
  out$baseline_age_weeks <- NA_integer_
  out$sigma <- NA_real_
  out$status <- "insufficient_history"

  # Rows the whole-history quantities (seasonal pattern, drift, spread) may
  # be fitted on: all of them, or only those before `fit_until`.
  fit <- if (is.null(fit_until)) rep(TRUE, n) else s$week < fit_until
  prof <- mp_seasonal_profile(s$week[fit], s$value[fit], min_weeks)
  if (is.null(prof)) return(out)

  y <- log(s$value)
  season <- prof[iso_week(s$week)]
  drift <- attr(prof, "drift")
  d <- y - season

  # base[t]: drift-free median level; centre[t]: the week it represents;
  # newest[t]: the latest observation it uses.
  base <- rep(NA_real_, n)
  centre <- rep(NA_real_, n)
  newest <- rep(NA_integer_, n)
  n_obs <- integer(n)
  for (t in seq_len(n)) {
    hi <- t - level_skip - 1
    if (hi < 1) next
    idx <- max(1, t - level_window):hi
    idx <- idx[!is.na(d[idx])]
    n_obs[t] <- length(idx)
    if (n_obs[t] >= min_level_obs) {
      base[t] <- stats::median(d[idx])
      centre[t] <- stats::median(idx)
      newest[t] <- max(idx)
    }
  }
  fresh <- !is.na(base)

  # Carry the last good baseline forward through gaps.
  last <- NA_integer_
  for (t in seq_len(n)) {
    if (fresh[t]) {
      last <- t
    } else if (!is.na(last)) {
      base[t] <- base[last]
      centre[t] <- centre[last]
      newest[t] <- newest[last]
      n_obs[t] <- n_obs[last]
    }
  }
  level <- base + drift * (seq_len(n) - centre)
  # 0 when the baseline is as fresh as the skip allows.
  age <- as.integer(seq_len(n) - newest - level_skip - 1L)

  norm <- level + season
  resid <- y - norm
  usable <- fresh & !is.na(resid) & fit
  if (sum(usable) < 26) {
    out$status <- "insufficient_history"
    return(out)
  }
  sigma0 <- stats::mad(resid[usable])
  if (!is.finite(sigma0) || sigma0 <= 0) sigma0 <- stats::sd(resid[usable])

  # A stale baseline is less certain: the level keeps wandering while no
  # data arrives. Treat that wander as a random walk whose weekly variance
  # comes from how much fresh baselines move over a year (after drift).
  yr <- which(fresh & c(rep(FALSE, 52), fresh[seq_len(max(0, n - 52))]) & fit)
  wander <- if (length(yr) >= 26) {
    stats::mad(base[yr] - base[yr - 52] - drift * (centre[yr] - centre[yr - 52]))^2 / 52
  } else 0
  stale_weeks <- pmax(0L, age)
  stale_weeks[is.na(stale_weeks)] <- 0L
  sigma <- sqrt(sigma0^2 + wander * stale_weeks)

  z <- resid / sigma
  pct <- exp(resid) - 1
  big <- abs(pct) >= min_pct
  signal <- ifelse(is.na(z), NA_character_,
            ifelse(abs(z) >= alert & big, "alert",
            ifelse(abs(z) >= watch & big, "watch", "normal")))
  direction <- ifelse(signal %in% c("watch", "alert"),
                      ifelse(z > 0, labels[["up"]], labels[["down"]]), NA_character_)

  run <- run_lengths(direction)

  out$norm_value <- exp(norm)
  out$lower <- exp(norm - watch * sigma)
  out$upper <- exp(norm + watch * sigma)
  out$pct_vs_norm <- pct
  out$z <- z
  out$signal <- signal
  out$direction <- direction
  out$run_weeks <- run
  out$confidence <- ifelse(is.na(z), NA_character_,
                    ifelse(n_obs >= high_conf_obs & age <= 8L, "high", "low"))
  out$baseline_age_weeks <- age
  out$sigma <- sigma
  out$status <- ifelse(is.na(norm), "no_baseline", "ok")
  out
}

#' Latest reading for every series
#'
#' @param shocks Output of [mp_detect_shocks()].
#' @param panel Output of [mp_load_panel()], for commodity, market and role.
#' @param as_of Reference week. Defaults to the latest week in `shocks`.
#' @return One row per panel series, with `weeks_since_data` showing how
#'   stale the latest reading is. Series with no data at all are included
#'   with `status = "no_data"`.
#' @export
mp_latest_status <- function(shocks, panel, as_of = NULL) {
  if (is.null(as_of)) {
    as_of <- if (nrow(shocks) > 0) max(shocks$week) else Sys.Date()
  }
  latest <- shocks[!is.na(shocks$value), ] |>
    dplyr::group_by(.data$series_id) |>
    dplyr::slice_max(.data$week, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()
  out <- panel[c("series_id", "commodity", "role", "live_market")] |>
    dplyr::rename(market = "live_market") |>
    dplyr::left_join(latest, by = "series_id")
  out$status[is.na(out$week)] <- "no_data"
  out$weeks_since_data <- as.integer(as.Date(as_of) - out$week) %/% 7L
  out$as_of <- as.Date(as_of)
  severity <- match(out$signal, c("alert", "watch", "normal"))
  out[order(out$commodity, severity, -abs(out$z %||% 0)), ]
}

#' How widespread shocks are, per commodity
#'
#' @param latest Output of [mp_latest_status()].
#' @param max_age Readings older than this many weeks are counted as stale.
#' @return One row per commodity.
#' @export
mp_breadth <- function(latest, max_age = 2) {
  latest |>
    dplyr::mutate(is_current = .data$status %in% "ok" & .data$weeks_since_data <= max_age) |>
    dplyr::group_by(.data$commodity) |>
    dplyr::summarise(
      markets = dplyr::n(),
      current = sum(.data$is_current),
      alerts = sum(.data$is_current & .data$signal %in% "alert"),
      watches = sum(.data$is_current & .data$signal %in% "watch"),
      up = sum(.data$is_current & .data$signal %in% c("watch", "alert") & .data$z > 0),
      down = sum(.data$is_current & .data$signal %in% c("watch", "alert") & .data$z < 0),
      low_confidence = sum(.data$is_current & .data$confidence %in% "low"),
      median_pct_vs_norm = if (any(.data$is_current)) {
        stats::median(.data$pct_vs_norm[.data$is_current])
      } else NA_real_,
      .groups = "drop"
    )
}

iso_week <- function(date) {
  pmin(as.integer(format(date, "%V")), 52L)
}

empty_shocks <- function(weekly) {
  out <- weekly
  for (col in c("norm_value", "lower", "upper", "pct_vs_norm", "z", "sigma")) out[[col]] <- numeric()
  for (col in c("signal", "direction", "confidence", "status")) out[[col]] <- character()
  out$run_weeks <- integer()
  out$baseline_age_weeks <- integer()
  out
}
