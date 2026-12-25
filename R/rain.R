#' Rainfall at the producing hubs
#'
#' Rain where crops grow moves prices weeks later: heavy rain at harvest
#' spoils tomato and onion in the field, and a weak monsoon cuts the next
#' crop. MandiPulse keeps weekly rainfall at the eight producing hubs of the
#' panel (`inst/extdata/rain_points.csv`, town centres, approximate to about
#' 0.01 degree), from NASA POWER's free daily API (no key; precipitation
#' `PRECTOTCORR`, mm a day, a few days behind real time).
#'
#' * `mp_rain_points()`: the hubs and their coordinates.
#' * `mp_power_rain()`: daily rainfall at one point from NASA POWER.
#' * `mp_fetch_rain()`: daily rainfall at every hub.
#' * `mp_rain_weekly()`: weekly totals (weeks start on Monday, as prices do).
#' * `mp_rain_anomaly()`: each week's rain over the last `k` weeks against
#'   the same weeks of the base years.
#'
#' A point near a market town stands for its growing area only roughly, and
#' city markets such as Azadpur draw from several states, so only producing
#' hubs have their own rainfall.
#'
#' @name rain
NULL

#' @rdname rain
#' @param path CSV of hubs: `series_id`, `place`, `state`, `lat`, `lon`.
#' @export
mp_rain_points <- function(path = system.file("extdata", "rain_points.csv", package = "mandipulse")) {
  utils::read.csv(path, stringsAsFactors = FALSE)
}

#' @rdname rain
#' @param lat,lon Coordinates in decimal degrees.
#' @param start,end First and last day.
#' @param base_url NASA POWER daily point endpoint (changed only in tests).
#' @return `mp_power_rain()`: `date` and `rain_mm` (missing days are `NA`).
#' @export
mp_power_rain <- function(lat, lon, start, end,
                          base_url = "https://power.larc.nasa.gov/api/temporal/daily/point") {
  resp <- httr2::request(base_url) |>
    httr2::req_url_query(parameters = "PRECTOTCORR", community = "AG",
                         latitude = lat, longitude = lon,
                         start = format(as.Date(start), "%Y%m%d"),
                         end = format(as.Date(end), "%Y%m%d"), format = "JSON") |>
    httr2::req_user_agent("mandipulse (https://github.com/404rush/mandipulse)") |>
    httr2::req_timeout(120) |>
    httr2::req_retry(max_tries = 4, backoff = function(i) 10 * i) |>
    httr2::req_perform()
  parse_power(httr2::resp_body_string(resp))
}

# NASA POWER JSON: properties$parameter$PRECTOTCORR is a map from "YYYYMMDD"
# to a value, with -999 for missing days.
parse_power <- function(json) {
  x <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  v <- x$properties$parameter$PRECTOTCORR
  if (is.null(v) || length(v) == 0) stop("NASA POWER returned no PRECTOTCORR values.", call. = FALSE)
  rain <- vapply(v, function(z) if (is.null(z)) NA_real_ else as.numeric(z), numeric(1))
  rain[rain < 0] <- NA_real_
  tibble::tibble(date = as.Date(names(v), "%Y%m%d"), rain_mm = unname(rain))
}

#' @rdname rain
#' @param points Output of `mp_rain_points()`.
#' @param fetch Function of `(lat, lon, start, end)` returning daily rain
#'   (changed only in tests).
#' @return `mp_fetch_rain()`: `series_id`, `date`, `rain_mm`.
#' @export
mp_fetch_rain <- function(points = mp_rain_points(), start = "1991-01-01", end = Sys.Date() - 1,
                          fetch = mp_power_rain) {
  parts <- lapply(seq_len(nrow(points)), function(i) {
    d <- fetch(points$lat[i], points$lon[i], start, end)
    d$series_id <- points$series_id[i]
    d[c("series_id", "date", "rain_mm")]
  })
  dplyr::bind_rows(parts)
}

#' @rdname rain
#' @param daily Output of `mp_fetch_rain()`.
#' @param min_days Days a week needs before its total counts (otherwise
#'   `NA`).
#' @return `mp_rain_weekly()`: `series_id`, `week` (Monday), `rain_mm`
#'   (total) and `days`.
#' @export
mp_rain_weekly <- function(daily, min_days = 7) {
  d <- daily[!is.na(daily$rain_mm), ]
  d$week <- d$date - (as.integer(format(d$date, "%u")) - 1L)
  out <- d |>
    dplyr::group_by(.data$series_id, .data$week) |>
    dplyr::summarise(rain_mm = sum(.data$rain_mm), days = dplyr::n(), .groups = "drop")
  out$rain_mm[out$days < min_days] <- NA_real_
  out[order(out$series_id, out$week), ]
}

#' @rdname rain
#' @param weekly Output of `mp_rain_weekly()`.
#' @param k Weeks in each total.
#' @param base_years Years that set what is normal. Only years before the
#'   week's own year are used, so an anomaly never looks ahead.
#' @return `mp_rain_anomaly()`: `series_id`, `week`, `rain_k` (mm over the
#'   last `k` weeks), `normal_k` (median of the same `k` weeks in the base
#'   years), `anomaly` (`log((rain_k + 10) / (normal_k + 10))`, so 10 mm
#'   damps changes in dry seasons), `percentile` (share of base years with
#'   less rain) and `flag` (`"heavy"` at or above the 90th percentile,
#'   `"dry"` at or below the 10th when the normal is at least 20 mm,
#'   otherwise `NA`).
#' @export
mp_rain_anomaly <- function(weekly, k = 4, base_years = 1991:2020) {
  if (nrow(weekly) == 0) {
    return(tibble::tibble(series_id = character(), week = as.Date(character()),
                          rain_k = numeric(), normal_k = numeric(), anomaly = numeric(),
                          percentile = numeric(), flag = character()))
  }
  parts <- lapply(split(weekly, weekly$series_id), function(s) {
    s <- s[order(s$week), ]
    full <- tibble::tibble(week = seq(min(s$week), max(s$week), by = 7))
    full$rain_mm <- s$rain_mm[match(full$week, s$week)]
    r <- full$rain_mm
    tot <- rep(NA_real_, length(r))
    if (length(r) >= k) {
      for (t in k:length(r)) tot[t] <- sum(r[(t - k + 1):t])
    }
    woy <- pmin(as.integer(format(full$week, "%V")), 52L)
    yr <- as.integer(format(full$week, "%Y"))
    normal <- pct <- rep(NA_real_, length(r))
    for (t in seq_along(r)) {
      if (is.na(tot[t])) next
      base <- which(woy == woy[t] & yr %in% base_years & yr < yr[t] & !is.na(tot))
      if (length(base) < 5) next
      normal[t] <- stats::median(tot[base])
      pct[t] <- mean(tot[base] < tot[t])
    }
    flag <- ifelse(is.na(pct), NA_character_,
            ifelse(pct >= 0.9, "heavy",
            ifelse(pct <= 0.1 & normal >= 20, "dry", NA_character_)))
    tibble::tibble(series_id = s$series_id[1], week = full$week, rain_k = tot,
                   normal_k = normal, anomaly = log((tot + 10) / (normal + 10)),
                   percentile = pct, flag = flag)
  })
  dplyr::bind_rows(parts)
}

#' Read stored rainfall, and the latest rain at each hub
#'
#' `mp_read_rain()` reads `data/rain/weekly.csv` (written by
#' `scripts/rain_update.R`); with no file it returns an empty table, so the
#' weekly analysis runs before the first rain update. `mp_rain_watch()`
#' gives, for each hub, rain over the latest complete 4 weeks against the
#' same weeks of 1991-2020.
#'
#' @param dir Folder holding `weekly.csv`.
#' @param weekly Output of `mp_read_rain()` or [mp_rain_weekly()].
#' @param points Output of [mp_rain_points()].
#' @return `mp_read_rain()`: as [mp_rain_weekly()]. `mp_rain_watch()`: one
#'   row per hub: `series_id`, `place`, `state`, `week` (last week of the
#'   four), `rain_4w`, `normal_4w`, `percentile` and `flag`.
#' @export
mp_read_rain <- function(dir = "data/rain") {
  f <- file.path(dir, "weekly.csv")
  if (!file.exists(f)) {
    return(tibble::tibble(series_id = character(), week = as.Date(character()),
                          rain_mm = numeric(), days = integer()))
  }
  x <- utils::read.csv(f, stringsAsFactors = FALSE)
  tibble::tibble(series_id = x$series_id, week = as.Date(x$week),
                 rain_mm = as.numeric(x$rain_mm), days = as.integer(x$days))
}

#' @rdname mp_read_rain
#' @export
mp_rain_watch <- function(weekly, points = mp_rain_points()) {
  empty <- tibble::tibble(series_id = character(), place = character(), state = character(),
                          week = as.Date(character()), rain_4w = numeric(),
                          normal_4w = numeric(), percentile = numeric(), flag = character())
  if (nrow(weekly) == 0) return(empty)
  a <- mp_rain_anomaly(weekly, k = 4)
  a <- a[!is.na(a$rain_k), ]
  if (nrow(a) == 0) return(empty)
  latest <- a |>
    dplyr::group_by(.data$series_id) |>
    dplyr::slice_max(.data$week, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()
  out <- dplyr::left_join(latest, points[c("series_id", "place", "state")], by = "series_id")
  tibble::tibble(series_id = out$series_id, place = out$place, state = out$state,
                 week = out$week, rain_4w = out$rain_k, normal_4w = out$normal_k,
                 percentile = out$percentile, flag = out$flag)
}

#' Does rainfall improve the forecasts? A backtest experiment
#'
#' Adds a rainfall correction to the blend forecast and checks it on years
#' it was not fitted on. For each crop and horizon, the blend's log error on
#' origins up to `train_end` is regressed on two rainfall anomalies known at
#' the origin: the last 4 and the last 12 weeks, both ending the week
#' before the origin (rain data arrive a few days late). A producing hub
#' uses its own rain; a city market uses the mean over its crop's producing
#' hubs. The fitted correction is then applied to origins from `test_start`
#' and compared with the plain blend: mean absolute percentage error, and a
#' Diebold-Mariano test on absolute log errors (errors in the same week
#' averaged first, Newey-West variance).
#'
#' This is an experiment. The published forecast does not use rainfall
#' unless this shows a clear gain on the test years.
#'
#' @param bt Output of [mp_backtest()].
#' @param rain_weekly Output of [mp_rain_weekly()].
#' @param panel Output of [mp_load_panel()] (`series_id`, `commodity`,
#'   `role`).
#' @param model Forecast to correct.
#' @param train_end,test_start Last training origin and first test origin.
#' @return One row per crop and horizon: `n_train`, `n_test`, `coef_4w`,
#'   `coef_12w`, `mape_blend`, `mape_rain`, `skill` (1 minus the ratio of
#'   mean absolute log errors) and `dm_p`.
#' @export
mp_rain_experiment <- function(bt, rain_weekly, panel, model = "blend",
                               train_end = "2018-12-31", test_start = "2019-01-01") {
  empty <- tibble::tibble(crop = character(), h = integer(), n_train = integer(),
                          n_test = integer(), coef_4w = numeric(), coef_12w = numeric(),
                          mape_blend = numeric(), mape_rain = numeric(), skill = numeric(),
                          dm_p = numeric())
  if (nrow(rain_weekly) == 0 || nrow(bt) == 0) return(empty)
  feats <- rain_features(rain_weekly, panel)
  if (nrow(feats) == 0) return(empty)
  d <- bt[bt$model == model & !is.na(bt$pred) & !is.na(bt$actual), ]
  d <- dplyr::inner_join(d, feats, by = c("series_id", "origin"))
  d <- d[!is.na(d$a4) & !is.na(d$a12), ]
  d$crop <- panel$commodity[match(d$series_id, panel$series_id)]
  d$err <- d$actual - d$pred
  rows <- list()
  for (crop in sort(unique(d$crop))) {
    for (h in sort(unique(d$h))) {
      x <- d[d$crop == crop & d$h == h, ]
      tr <- x[x$origin <= as.Date(train_end), ]
      te <- x[x$origin >= as.Date(test_start), ]
      if (nrow(tr) < 100 || nrow(te) < 30) next
      fit <- stats::lm(err ~ a4 + a12, data = tr)
      adj <- stats::predict(fit, newdata = te)
      pred_rain <- te$pred + adj
      e_plain <- abs(te$actual - te$pred)
      e_rain <- abs(te$actual - pred_rain)
      rows[[length(rows) + 1]] <- tibble::tibble(
        crop = crop, h = as.integer(h), n_train = nrow(tr), n_test = nrow(te),
        coef_4w = unname(stats::coef(fit)["a4"]), coef_12w = unname(stats::coef(fit)["a12"]),
        mape_blend = mean(abs(exp(te$pred - te$actual) - 1)),
        mape_rain = mean(abs(exp(pred_rain - te$actual) - 1)),
        skill = 1 - mean(e_rain) / mean(e_plain),
        dm_p = dm_test(e_plain - e_rain, te$origin, h)
      )
    }
  }
  if (length(rows) == 0) return(empty)
  dplyr::bind_rows(rows)
}

# Rainfall anomalies known at each origin, for each panel series.
rain_features <- function(rain_weekly, panel) {
  a4 <- mp_rain_anomaly(rain_weekly, k = 4)
  a12 <- mp_rain_anomaly(rain_weekly, k = 12)
  hub <- dplyr::inner_join(a4[c("series_id", "week", "anomaly")],
                           a12[c("series_id", "week", "anomaly")],
                           by = c("series_id", "week"), suffix = c("_4", "_12"))
  hub$crop <- panel$commodity[match(hub$series_id, panel$series_id)]
  crop_mean <- hub |>
    dplyr::group_by(.data$crop, .data$week) |>
    dplyr::summarise(a4 = mean(.data$anomaly_4, na.rm = TRUE),
                     a12 = mean(.data$anomaly_12, na.rm = TRUE), .groups = "drop")
  out <- lapply(seq_len(nrow(panel)), function(i) {
    id <- panel$series_id[i]
    f <- if (id %in% hub$series_id) {
      h <- hub[hub$series_id == id, ]
      tibble::tibble(week = h$week, a4 = h$anomaly_4, a12 = h$anomaly_12)
    } else {
      cm <- crop_mean[crop_mean$crop == panel$commodity[i], ]
      tibble::tibble(week = cm$week, a4 = cm$a4, a12 = cm$a12)
    }
    if (nrow(f) == 0) return(NULL)
    # Rain of the week before the origin week: known when the forecast is made.
    tibble::tibble(series_id = id, origin = f$week + 7, a4 = f$a4, a12 = f$a12)
  })
  out <- dplyr::bind_rows(out)
  out$a4[!is.finite(out$a4)] <- NA_real_
  out$a12[!is.finite(out$a12)] <- NA_real_
  out
}
