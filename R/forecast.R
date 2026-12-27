#' Forecast models
#'
#' All forecasts are for the weekly price `h` weeks after the origin week,
#' on the log scale:
#'
#' * `naive`: no change from this week.
#' * `snaive`: the same week last year.
#' * `sa_naive`: no change in the seasonally adjusted price; the seasonal
#'   pattern alone moves the forecast.
#' * `reversion`: the seasonally adjusted change is predicted from how far
#'   the price is from its past-year median level and from its own 4-week
#'   momentum, with one regression per horizon. Prices that have shot up tend
#'   to come back down.
#' * `ripple`: as `reversion`, plus the 4-week momentum of the market whose
#'   past moves best predicted this one (chosen from past data only). This
#'   is how a shock at a producing hub can warn a consuming city.
#' * `ets` and `arima`: standard benchmarks from the forecasting literature,
#'   on the seasonally adjusted log price. `ets` is simple exponential
#'   smoothing (ETS(A,N,N), the same model as ARIMA(0,1,1)); `arima` is
#'   ARIMA(1,1,0), which carries part of the latest weekly change forward.
#'   Both are fitted with [stats::arima()] at each refit, on data up to the
#'   refit week. If a fit fails, `ets` falls back to the latest value and
#'   `arima` to no change, so they never drop cases from the comparison.
#' * `blend`: the average of `naive` and `ripple` (or `reversion` for a
#'   market without a leader). This is the production model. Chosen by
#'   backtesting on 2012-2018 and confirmed on 2019-2025, where it beat
#'   "no change" at every horizon while the other models lost to it one
#'   week ahead. Averaging a cautious and an ambitious forecast is a
#'   well-known way to keep most of the gain and little of the risk.
#'
#' @return A character vector.
#' @export
mp_forecast_models <- function() {
  c("naive", "snaive", "sa_naive", "ets", "arima", "reversion", "ripple", "blend")
}

#' Rolling-origin backtest of the forecast models
#'
#' Walks forward through history. Every `refit_every` weeks from `start`,
#' the seasonal patterns, regression coefficients, leader markets and
#' prediction intervals are re-estimated from data up to that week only.
#' Each week until the next refit then becomes a forecast origin, using
#' data up to that origin. Nothing after the origin is used, so the errors
#' are what the system would have made at the time.
#'
#' Prediction intervals (80%) come from the 10th and 90th percentiles of
#' each model's past errors at that horizon. Only weeks that were actually
#' reported (not interpolated) count as outcomes.
#'
#' @param weekly Output of [mp_weekly_series()].
#' @param panel Output of [mp_load_panel()], for which markets share a
#'   commodity.
#' @param horizons Weeks ahead to forecast.
#' @param start First refit week.
#' @param end Last origin week (defaults to the last week in `weekly`).
#' @param refit_every Weeks between refits.
#' @return One row per series, origin, horizon and model: `series_id`,
#'   `origin`, `h`, `model`, `pred`, `lo`, `hi` and `actual` (all log
#'   prices), and `leader` for the ripple model.
#' @export
mp_backtest <- function(weekly, panel, horizons = 1:4, start = "2012-01-02",
                        end = NULL, refit_every = 26) {
  W <- wide_log(weekly)
  n <- length(W$weeks)
  first <- which(W$weeks >= as.Date(start))[1]
  last <- if (is.null(end)) n else max(which(W$weeks <= as.Date(end)))
  if (is.na(first) || first > last) return(empty_backtest())

  out <- list()
  for (r in seq(first, last, by = refit_every)) {
    fit <- fit_block(W, r, panel, horizons)
    origins <- r:min(r + refit_every - 1, last)
    out[[length(out) + 1]] <- predict_block(fit, W, origins, horizons)
  }
  res <- dplyr::bind_rows(out)
  res[!is.na(res$actual), ]
}

#' Score backtest forecasts
#'
#' Models are compared on the same cases only: a series, origin and horizon
#' counts only if every model that applies to that series produced a
#' forecast for it. (A market with no leader has no ripple model; it is
#' compared on the other four.)
#'
#' @param bt Output of [mp_backtest()].
#' @param by Grouping columns, usually `c("series_id", "model", "h")` or
#'   `c("model", "h")` for an overall view.
#' @return One row per group with `n`, `mape` (mean absolute percentage
#'   error), `skill` (1 minus the model's mean absolute log error divided
#'   by the naive model's, so 0.1 means 10% smaller errors than "no change"),
#'   `coverage` of the 80% intervals and their mean `interval_score`
#'   (Gneiting and Raftery, 2007, on the log scale: interval width plus a
#'   penalty for outcomes outside it; lower is better).
#' @export
mp_backtest_summary <- function(bt, by = c("series_id", "model", "h")) {
  if (nrow(bt) == 0) return(tibble::tibble())
  comparable_cases(bt) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(by))) |>
    dplyr::summarise(
      n = dplyr::n(),
      mape = mean(abs(exp(.data$pred - .data$actual) - 1)),
      skill = 1 - mean(abs(.data$actual - .data$pred)) / mean(.data$naive_err),
      coverage = mean(.data$actual >= .data$lo & .data$actual <= .data$hi),
      interval_score = mean(interval_score(.data$actual, .data$lo, .data$hi)),
      .groups = "drop"
    )
}

# Forecasts every model made: a market, origin and horizon count only if
# all the models that ever forecast that market have a forecast there.
comparable_cases <- function(bt) {
  bt |>
    dplyr::group_by(.data$series_id, .data$model) |>
    dplyr::filter(any(!is.na(.data$pred))) |>
    dplyr::group_by(.data$series_id) |>
    dplyr::mutate(n_models = dplyr::n_distinct(.data$model)) |>
    dplyr::group_by(.data$series_id, .data$origin, .data$h) |>
    dplyr::filter(sum(!is.na(.data$pred)) == .data$n_models[1]) |>
    dplyr::mutate(naive_err = abs(.data$actual - .data$pred[.data$model == "naive"])) |>
    dplyr::ungroup()
}

#' Is one model really better than "no change"? By crop and season
#'
#' An average gain can hide a crop or season where a model does worse, and
#' a small gain may be luck. For every horizon this compares `model` with
#' the naive forecast overall, for each crop, and for two halves of the
#' year (June to November, when tomato and onion prices usually peak, and
#' December to May), on the same forecasts as [mp_backtest_summary()].
#'
#' `dm_p` is the p-value of a Diebold-Mariano test (Diebold and Mariano,
#' 1995) that both forecasts are equally accurate, on absolute log errors.
#' Errors in the same week are averaged first, because markets move
#' together, and the variance allows for the overlap of h-week forecasts
#' (Newey-West, h - 1 lags). Below 0.05, the gain is unlikely to be luck.
#'
#' @param bt Output of [mp_backtest()].
#' @param panel Output of [mp_load_panel()].
#' @param model Model to compare with "no change".
#' @return One row per group and horizon: `group_type` (all, crop or
#'   season), `group`, `h`, `n`, `mape`, `mape_naive`, `skill` and `dm_p`.
#' @export
mp_accuracy_breakdown <- function(bt, panel, model = "blend") {
  empty <- tibble::tibble(group_type = character(), group = character(), h = integer(),
                          n = integer(), mape = numeric(), mape_naive = numeric(),
                          skill = numeric(), dm_p = numeric())
  if (nrow(bt) == 0) return(empty)
  all <- comparable_cases(bt)
  cc <- all[all$model == model, ]
  if (nrow(cc) == 0) return(empty)
  nv <- all[all$model == "naive", c("series_id", "origin", "h", "pred")]
  names(nv)[4] <- "pred_naive"
  cc <- dplyr::left_join(cc, nv, by = c("series_id", "origin", "h"))
  cc$crop <- panel$commodity[match(cc$series_id, panel$series_id)]
  month <- as.integer(format(cc$origin, "%m"))
  cc$season <- ifelse(month %in% 6:11, "June to November", "December to May")
  groups <- list(all = rep("All", nrow(cc)), crop = cc$crop, season = cc$season)
  rows <- list()
  for (gt in names(groups)) {
    for (g in sort(unique(groups[[gt]]))) {
      for (h in sort(unique(cc$h))) {
        x <- cc[groups[[gt]] == g & cc$h == h, ]
        if (nrow(x) < 30) next
        err <- abs(x$actual - x$pred)
        rows[[length(rows) + 1]] <- tibble::tibble(
          group_type = gt, group = g, h = as.integer(h), n = nrow(x),
          mape = mean(abs(exp(x$pred - x$actual) - 1)),
          mape_naive = mean(abs(exp(x$pred_naive - x$actual) - 1)),
          skill = 1 - mean(err) / mean(x$naive_err),
          dm_p = dm_test(x$naive_err - err, x$origin, h)
        )
      }
    }
  }
  dplyr::bind_rows(rows)
}

#' Is the forecast gain real? Ranges, a small-sample test and year by year
#'
#' [mp_accuracy_breakdown()] gives one number and one p-value per group.
#' This adds three checks on the same backtest forecasts:
#'
#' * `low` and `high`: a 90% range for the gain (`skill`, 1 minus the ratio
#'   of mean absolute log errors against "no change") from a moving-block
#'   bootstrap over forecast weeks, so that weeks close together, which
#'   share errors, are resampled together.
#' * `dm_p_hln`: the Diebold-Mariano p-value with the Harvey, Leybourne and
#'   Newbold (1997) correction for small samples and a t distribution. It
#'   is larger than `dm_p` when there are few weeks.
#' * Rows for each calendar year of forecast origins (`group_type` "year"),
#'   so a gain that comes from one or two years shows up.
#'
#' @param bt Output of [mp_backtest()].
#' @param panel Output of [mp_load_panel()].
#' @param model Model to compare with "no change".
#' @param from First forecast origin to include.
#' @param reps Bootstrap resamples.
#' @param block Weeks in each bootstrap block.
#' @param seed Random seed, so the ranges can be reproduced.
#' @return One row per group and horizon: `group_type` (all, crop or year),
#'   `group`, `h`, `weeks`, `n`, `skill`, `low`, `high`, `dm_p` and
#'   `dm_p_hln`.
#' @export
mp_gain_check <- function(bt, panel, model = "blend", from = "2019-01-01", reps = 2000,
                          block = 8, seed = 1) {
  empty <- tibble::tibble(group_type = character(), group = character(), h = integer(),
                          weeks = integer(), n = integer(), skill = numeric(), low = numeric(),
                          high = numeric(), dm_p = numeric(), dm_p_hln = numeric())
  if (nrow(bt) == 0) return(empty)
  all <- comparable_cases(bt[bt$origin >= as.Date(from), ])
  cc <- all[all$model == model, ]
  if (nrow(cc) == 0) return(empty)
  cc$err <- abs(cc$actual - cc$pred)
  cc$crop <- panel$commodity[match(cc$series_id, panel$series_id)]
  cc$year <- format(cc$origin, "%Y")
  groups <- list(all = rep("All", nrow(cc)), crop = cc$crop, year = cc$year)
  set.seed(seed)
  rows <- list()
  for (gt in names(groups)) {
    for (g in sort(unique(groups[[gt]]))) {
      for (h in sort(unique(cc$h))) {
        x <- cc[groups[[gt]] == g & cc$h == h, ]
        if (nrow(x) < 30) next
        wk <- x |>
          dplyr::group_by(.data$origin) |>
          dplyr::summarise(e = sum(.data$err), nv = sum(.data$naive_err), .groups = "drop") |>
          dplyr::arrange(.data$origin)
        nw <- nrow(wk)
        boot <- if (nw >= 2 * block) {
          starts <- seq_len(nw - block + 1)
          k <- ceiling(nw / block)
          vapply(seq_len(reps), function(r) {
            ix <- as.vector(outer(0:(block - 1), sample(starts, k, replace = TRUE), "+"))[1:nw]
            1 - sum(wk$e[ix]) / sum(wk$nv[ix])
          }, numeric(1))
        } else numeric()
        rows[[length(rows) + 1]] <- tibble::tibble(
          group_type = gt, group = g, h = as.integer(h), weeks = nw, n = nrow(x),
          skill = 1 - sum(x$err) / sum(x$naive_err),
          low = if (length(boot)) stats::quantile(boot, 0.05, names = FALSE) else NA_real_,
          high = if (length(boot)) stats::quantile(boot, 0.95, names = FALSE) else NA_real_,
          dm_p = dm_test(x$naive_err - x$err, x$origin, h),
          dm_p_hln = dm_test(x$naive_err - x$err, x$origin, h, hln = TRUE)
        )
      }
    }
  }
  dplyr::bind_rows(rows)
}

# Diebold-Mariano p-value for a loss difference, averaged within origin
# weeks, with a Newey-West variance of h - 1 lags. With `hln = TRUE`, the
# Harvey-Leybourne-Newbold small-sample correction and a t distribution.
dm_test <- function(loss_diff, origin, h, hln = FALSE) {
  d <- tapply(loss_diff, origin, mean)
  n <- length(d)
  if (n < 10) return(NA_real_)
  dbar <- mean(d)
  gamma <- function(k) mean((d[(k + 1):n] - dbar) * (d[1:(n - k)] - dbar))
  lags <- seq_len(max(0, h - 1))
  v <- (gamma(0) + 2 * sum(vapply(lags, function(k) (1 - k / h) * gamma(k), numeric(1)))) / n
  if (!is.finite(v) || v <= 0) return(NA_real_)
  stat <- dbar / sqrt(v)
  if (!hln) return(2 * stats::pnorm(-abs(stat)))
  adj <- sqrt((n + 1 - 2 * h + h * (h - 1) / n) / n)
  2 * stats::pt(-abs(stat * adj), df = n - 1)
}

# Interval score for central 80% intervals (Gneiting and Raftery, 2007):
# the width, plus a penalty of 2 / 0.2 times how far the outcome falls
# outside. Lower is better. Rewards intervals that are narrow and right.
interval_score <- function(y, lo, hi, alpha = 0.2) {
  (hi - lo) + (2 / alpha) * pmax(0, lo - y) + (2 / alpha) * pmax(0, y - hi)
}

#' Pick each market's model from its backtest
#'
#' The model with the best average skill over all horizons wins. The choice
#' is made on the backtest period, so it is in-sample in that sense.
#'
#' @param summary Output of [mp_backtest_summary()] by series, model and
#'   horizon.
#' @return A tibble with `series_id`, `model` and `skill`.
#' @export
mp_choose_models <- function(summary) {
  summary |>
    dplyr::group_by(.data$series_id, .data$model) |>
    dplyr::summarise(skill = mean(.data$skill), .groups = "drop") |>
    dplyr::group_by(.data$series_id) |>
    dplyr::slice_max(.data$skill, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()
}

#' Forecast the next few weeks for every market with current data
#'
#' Fits on all data, then forecasts from each market's latest reported
#' week. Markets whose latest report is more than `max_age` weeks older
#' than the newest week in the data are skipped. If a market's chosen model
#' cannot run (for example, the past-year level needs at least 13 reported
#' weeks, which is not the case just after a long gap), it falls back to
#' `sa_naive`, then `naive`, and says so in `note`.
#'
#' @param weekly Output of [mp_weekly_series()].
#' @param panel Output of [mp_load_panel()].
#' @param chosen Optional output of [mp_choose_models()] to use a different
#'   model per market. Markets not listed use `model`.
#' @param model Default model, `blend` (see [mp_forecast_models()]).
#' @param horizons Weeks ahead.
#' @param max_age Largest allowed age of the latest report, in weeks.
#' @return One row per market and horizon: `series_id`, `origin`, `h`,
#'   `target_week`, `model`, `forecast`, `lo` and `hi` (rupees per
#'   quintal), `leader`, `note`, and, for the blend, where its move comes
#'   from: `part_season`, `part_normal` (pull toward the past-year level),
#'   `part_momentum` (the market's own 4-week trend), `part_leader` (the
#'   leading market's 4-week trend) and `part_constant`, in log points that
#'   sum to `log(forecast / price)`, and `why`, the same in one line.
#' @export
mp_forecast_latest <- function(weekly, panel, chosen = NULL, model = "blend",
                               horizons = 1:4, max_age = 2) {
  W <- wide_log(weekly)
  n <- length(W$weeks)
  fit <- fit_block(W, n, panel, horizons)
  rows <- list()
  for (j in seq_len(ncol(W$y))) {
    id <- colnames(W$y)[j]
    seen <- which(!is.na(W$y[, j]) & W$obs[, j])
    if (length(seen) == 0) next
    t0 <- max(seen)
    if (n - t0 > max_age) next
    want <- if (!is.null(chosen) && id %in% chosen$series_id) {
      chosen$model[chosen$series_id == id]
    } else model
    for (h in horizons) {
      note <- ""
      p <- NULL
      for (m in unique(c(want, "sa_naive", "naive"))) {
        p <- predict_one(fit, W, j, t0, h, m)
        if (!is.na(p["pred"])) break
      }
      if (m != want) note <- paste0(want, " unavailable (too little recent data), used ", m)
      parts <- if (m == "blend") explain_blend(fit, W, j, t0, h) else NULL
      if (is.null(parts)) parts <- c(season = NA, normal = NA, momentum = NA, leader = NA, constant = NA)
      leader <- if (m %in% c("ripple", "blend")) fit$leader_id[j] else NA_character_
      rows[[length(rows) + 1]] <- tibble::tibble(
        series_id = id, origin = W$weeks[t0], h = h,
        target_week = W$weeks[t0] + 7 * h, model = m,
        forecast = exp(p[["pred"]]), lo = exp(p[["lo"]]), hi = exp(p[["hi"]]),
        leader = leader,
        note = note,
        part_season = parts[["season"]], part_normal = parts[["normal"]],
        part_momentum = parts[["momentum"]], part_leader = parts[["leader"]],
        part_constant = parts[["constant"]],
        why = why_text(parts, panel$live_market[match(leader, panel$series_id)])
      )
    }
  }
  dplyr::bind_rows(rows)
}

# ---- internals ------------------------------------------------------------

wide_log <- function(weekly) {
  weeks <- seq(min(weekly$week), max(weekly$week), by = 7)
  ids <- sort(unique(weekly$series_id))
  y <- matrix(NA_real_, length(weeks), length(ids), dimnames = list(NULL, ids))
  obs <- matrix(FALSE, length(weeks), length(ids), dimnames = list(NULL, ids))
  ij <- cbind(match(weekly$week, weeks), match(weekly$series_id, ids))
  y[ij] <- log(weekly$value)
  obs[ij] <- !is.na(weekly$value) & !(weekly$filled %in% TRUE)
  list(weeks = weeks, y = y, obs = obs, ids = ids)
}

shift <- function(x, k) {
  n <- length(x)
  if (k >= 0) c(rep(NA, k), x)[seq_len(n)] else c(x, rep(NA, -k))[(1 - k):(n - k)]
}

roll_median <- function(x, width, min_obs) {
  n <- length(x)
  out <- rep(NA_real_, n)
  for (t in seq_len(n)) {
    v <- x[max(1, t - width + 1):t]
    v <- v[!is.na(v)]
    if (length(v) >= min_obs) out[t] <- stats::median(v)
  }
  out
}

# Everything a forecast needs, estimated from weeks 1..r only. Prediction
# intervals come from out-of-sample errors: the same models are also fitted
# on weeks 1..(r - holdout) and used to forecast the `holdout` weeks after
# that. In-sample residuals would understate real errors. If there is not
# enough history for a holdout, in-sample residuals are used instead.
fit_block <- function(W, r, panel, horizons, holdout = 104) {
  main <- estimate_block(W, r, panel, horizons)
  hold <- if (r - holdout >= 208) estimate_block(W, r - holdout, panel, horizons) else NULL
  qs <- list()
  for (h in horizons) {
    for (j in seq_len(ncol(W$y))) {
      for (model in mp_forecast_models()) {
        key <- paste(model, h, j)
        e <- numeric()
        if (!is.null(hold)) {
          tt <- (r - holdout + 1):(r - h)
          tt <- tt[W$obs[tt, j] & W$obs[tt + h, j]]
          p <- predict_vec(hold, W, j, tt, h, model, intervals = FALSE)[, "pred"]
          e <- W$y[tt + h, j] - p
          e <- e[!is.na(e)]
        }
        if (length(e) < 40) e <- main$insample[[key]]
        if (length(e) >= 40) qs[[key]] <- stats::quantile(e, c(0.1, 0.9), names = FALSE)
      }
    }
  }
  main$qs <- qs
  main
}

estimate_block <- function(W, r, panel, horizons) {
  n <- length(W$weeks)
  m <- ncol(W$y)
  woy <- iso_week(W$weeks)
  y_train <- W$y
  y_train[-seq_len(r), ] <- NA
  # Gap-filled weeks at the end of the training window were interpolated
  # from a price after week r. Fit nothing on them. (Filled weeks inside
  # the window only used prices up to r and stay, so the seasonal fit keeps
  # its unbroken runs.)
  late_fill <- matrix(FALSE, n, m)
  for (j in seq_len(m)) {
    last_real <- utils::tail(which(W$obs[seq_len(r), j]), 1)
    if (length(last_real) && last_real < r) late_fill[(last_real + 1):r, j] <- TRUE
  }
  y_train[late_fill] <- NA

  prof <- vector("list", m)
  s <- matrix(NA_real_, n, m)
  for (j in seq_len(m)) {
    p <- mp_seasonal_profile(W$weeks[seq_len(r)], exp(y_train[seq_len(r), j]))
    if (!is.null(p)) {
      prof[[j]] <- p
      s[, j] <- p[woy]
    }
  }
  # Features at week t use data up to t only, so the full series can be
  # used here; training rows below are limited to t + h <= r.
  d <- W$y - s
  bench <- fit_benchmarks(d, r, exclude = late_fill)
  mu <- apply(d, 2, roll_median, width = 52, min_obs = 13)
  dev <- d - mu
  mom <- apply(d, 2, function(x) x - shift(x, 4))
  # A leader's move counts only in weeks it really reported: a gap-filled
  # week is interpolated from the leader's next price, which a forecaster
  # would not yet have.
  mom_live <- mom
  mom_live[!W$obs] <- NA

  com <- panel$commodity[match(W$ids, panel$series_id)]
  leader <- rep(NA_integer_, m)
  for (j in seq_len(m)) {
    cand <- setdiff(which(com == com[j]), j)
    if (length(cand) == 0) next
    target <- shift(d[, j], -4) - d[, j]
    ok_t <- seq_len(n) + 4 <= r
    score <- vapply(cand, function(k) {
      ok <- ok_t & !is.na(target) & !is.na(mom_live[, k])
      if (sum(ok) < 100) return(NA_real_)
      stats::cor(mom_live[ok, k], target[ok])
    }, numeric(1))
    if (any(score > 0.1, na.rm = TRUE)) leader[j] <- cand[which.max(score)]
  }
  lead_mom <- sapply(seq_len(m), function(j) {
    if (is.na(leader[j])) rep(NA_real_, n) else mom_live[, leader[j]]
  })
  lead_mom <- matrix(lead_mom, n, m)

  coefs <- list()
  insample <- list()
  for (h in horizons) {
    tt <- seq_len(n)
    in_train <- tt + h <= r
    for (j in seq_len(m)) {
      tgt_ok <- in_train & c(W$obs[-seq_len(h), j], rep(FALSE, h))
      dtarget <- shift(d[, j], -h) - d[, j]
      err <- list(
        naive = shift(W$y[, j], -h) - W$y[, j],
        snaive = shift(W$y[, j], -h) - shift(W$y[, j], 52 - h),
        sa_naive = dtarget,
        ets = shift(d[, j], -h) - bench$level[, j],
        arima = shift(d[, j], -h) - (d[, j] + arima_step(d[, j], bench$phi[j], h))
      )
      for (model in c("reversion", "ripple")) {
        X <- if (model == "reversion") cbind(dev = dev[, j], mom = mom[, j]) else
          cbind(dev = dev[, j], mom = mom[, j], lead = lead_mom[, j])
        ok <- tgt_ok & stats::complete.cases(X) & !is.na(dtarget)
        key <- paste(model, h, j)
        if (sum(ok) < 52) next
        fitm <- stats::lm.fit(cbind(1, X[ok, , drop = FALSE]), dtarget[ok])
        coefs[[key]] <- fitm$coefficients
        err[[model]] <- rep(NA_real_, n)
        err[[model]][ok] <- fitm$residuals
      }
      if (!is.null(err$reversion)) {
        lead_err <- if (is.null(err$ripple)) err$reversion else
          ifelse(is.na(err$ripple), err$reversion, err$ripple)
        err$blend <- (err$naive + lead_err) / 2
      }
      for (model in names(err)) {
        e <- err[[model]][tgt_ok]
        insample[[paste(model, h, j)]] <- e[!is.na(e)]
      }
    }
  }
  list(prof = prof, s = s, d = d, dev = dev, mom = mom, lead_mom = lead_mom,
       level = bench$level, phi = bench$phi,
       leader = leader, leader_id = ifelse(is.na(leader), NA_character_, W$ids[leader]),
       coefs = coefs, insample = insample, woy = woy)
}

# Forecasts for series j from origins tvec, h weeks ahead, one model.
predict_vec <- function(fit, W, j, tvec, h, model, intervals = TRUE) {
  k <- length(tvec)
  na <- matrix(NA_real_, k, 3, dimnames = list(NULL, c("pred", "lo", "hi")))
  key <- paste(model, h, j)
  q <- if (intervals) fit$qs[[key]] else c(NA_real_, NA_real_)
  if (k == 0 || is.null(q)) return(na)
  y0 <- W$y[tvec, j]
  prof <- fit$prof[[j]]
  s_now <- if (is.null(prof)) NA_real_ else prof[iso_week(W$weeks[tvec])]
  s_then <- if (is.null(prof)) NA_real_ else prof[iso_week(W$weeks[tvec] + 7 * h)]
  pred <- switch(model,
    naive = y0,
    snaive = {
      idx <- tvec + h - 52
      out <- rep(NA_real_, k)
      out[idx >= 1] <- W$y[idx[idx >= 1], j]
      out
    },
    sa_naive = y0 + s_then - s_now,
    ets = fit$level[tvec, j] + s_then,
    arima = {
      dd <- fit$d[tvec, j]
      dd + arima_step(fit$d[, j], fit$phi[j], h)[tvec] + s_then
    },
    reversion = ,
    ripple = {
      b <- fit$coefs[[key]]
      if (is.null(b)) rep(NA_real_, k) else {
        X <- cbind(1, fit$dev[tvec, j], fit$mom[tvec, j])
        if (model == "ripple") X <- cbind(X, fit$lead_mom[tvec, j])
        y0 + as.vector(X %*% b) + s_then - s_now
      }
    },
    blend = {
      rip <- predict_vec(fit, W, j, tvec, h, "ripple", intervals = FALSE)[, "pred"]
      rev <- predict_vec(fit, W, j, tvec, h, "reversion", intervals = FALSE)[, "pred"]
      (y0 + ifelse(is.na(rip), rev, rip)) / 2
    }
  )
  na[, "pred"] <- pred
  na[, "lo"] <- pred + q[1]
  na[, "hi"] <- pred + q[2]
  na
}

# The blend's move from this week's price, in log points, split into its
# parts. blend = (naive + ripple) / 2, so its change is half the ripple
# model's change: half of each term of the regression, plus half the
# seasonal step. Falls back to `reversion` (no leader term) as the blend
# does. The parts sum to log(forecast) - log(price).
explain_blend <- function(fit, W, j, t, h) {
  prof <- fit$prof[[j]]
  if (is.null(prof)) return(NULL)
  season <- prof[iso_week(W$weeks[t] + 7 * h)] - prof[iso_week(W$weeks[t])]
  for (model in c("ripple", "reversion")) {
    b <- fit$coefs[[paste(model, h, j)]]
    if (is.null(b)) next
    x <- c(1, fit$dev[t, j], fit$mom[t, j])
    if (model == "ripple") x <- c(x, fit$lead_mom[t, j])
    if (any(is.na(x))) next
    terms <- unname(b * x) / 2
    return(c(season = unname(season) / 2, normal = terms[2], momentum = terms[3],
             leader = if (model == "ripple") terms[4] else 0, constant = terms[1]))
  }
  NULL
}

# One line saying where a forecast's move comes from, largest parts first.
why_text <- function(parts, leader_name = NA_character_) {
  if (is.null(parts) || any(is.na(parts))) return("")
  total <- exp(sum(parts)) - 1
  label <- c(season = "usual seasonal change", normal = "pull back toward normal",
             momentum = "its own recent trend",
             leader = if (is.na(leader_name)) "the leading market" else paste0(leader_name, "'s recent move"),
             constant = "average drift")
  p <- parts[abs(parts) >= 0.005]
  p <- p[order(-abs(p))]
  head <- if (abs(total) < 0.005) "About unchanged" else
    sprintf("%s %.0f%%", if (total >= 0) "Up" else "Down", abs(100 * total))
  if (length(p) == 0) return(paste0(head, ": no part above half a percent."))
  paste0(head, ": ", paste(sprintf("%s %+.0f%%", label[names(p)], 100 * p), collapse = ", "), ".")
}

predict_one <- function(fit, W, j, t, h, model) {
  predict_vec(fit, W, j, t, h, model)[1, ]
}

predict_block <- function(fit, W, origins, horizons) {
  n <- length(W$weeks)
  parts <- list()
  for (j in seq_len(ncol(W$y))) {
    tj <- origins[W$obs[origins, j]]
    for (h in horizons) {
      th <- tj[tj + h <= n]
      th <- th[W$obs[th + h, j]]
      if (length(th) == 0) next
      for (model in mp_forecast_models()) {
        p <- predict_vec(fit, W, j, th, h, model)
        ld <- if (model %in% c("ripple", "blend")) fit$leader_id[j] else NA_character_
        parts[[length(parts) + 1]] <- tibble::tibble(
          series_id = W$ids[j], origin = W$weeks[th], h = as.integer(h), model = model,
          pred = p[, "pred"], lo = p[, "lo"], hi = p[, "hi"], actual = W$y[th + h, j],
          leader = ld
        )
      }
    }
  }
  if (length(parts) == 0) return(empty_backtest())
  dplyr::bind_rows(parts)
}

# ETS(A,N,N) and ARIMA(1,1,0) on each seasonally adjusted series, fitted on
# weeks 1..r. Returns the smoothed level for every week (using data up to
# that week only) and the AR coefficient per series.
fit_benchmarks <- function(d, r, exclude = NULL) {
  n <- nrow(d)
  m <- ncol(d)
  level <- matrix(NA_real_, n, m)
  phi <- rep(0, m)
  for (j in seq_len(m)) {
    train <- d[seq_len(r), j]
    if (!is.null(exclude)) train[exclude[seq_len(r), j]] <- NA
    first <- which(!is.na(d[, j]))[1]
    if (is.na(first)) next
    alpha <- 1
    if (sum(!is.na(train)) >= 104) {
      ma <- tryCatch(stats::coef(stats::arima(train, order = c(0, 1, 1)))[["ma1"]],
                     error = function(e) NA_real_)
      if (is.finite(ma)) alpha <- min(1, max(0.01, 1 + ma))
      ar <- tryCatch(stats::coef(stats::arima(train, order = c(1, 1, 0)))[["ar1"]],
                     error = function(e) NA_real_)
      if (is.finite(ar)) phi[j] <- ar
    }
    L <- NA_real_
    x <- d[, j]
    for (t in first:n) {
      L <- if (is.na(x[t])) L else if (is.na(L)) x[t] else alpha * x[t] + (1 - alpha) * L
      level[t, j] <- L
    }
  }
  list(level = level, phi = phi)
}

# The ARIMA(1,1,0) forecast of the change over h weeks, for every week:
# the latest weekly change times phi + phi^2 + ... + phi^h. A missing
# previous week counts as no change.
arima_step <- function(x, phi, h) {
  dx <- x - shift(x, 1)
  dx[is.na(dx)] <- 0
  dx * sum(phi^seq_len(h))
}

empty_backtest <- function() {
  tibble::tibble(series_id = character(), origin = as.Date(character()), h = integer(),
                 model = character(), pred = numeric(), lo = numeric(), hi = numeric(),
                 actual = numeric(), leader = character())
}
