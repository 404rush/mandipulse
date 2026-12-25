#' Combine CEDA history and live prices into one daily series per market
#'
#' * CEDA rows are matched to the panel by `market_id`; live and manually
#'   downloaded rows by commodity, state and market name (`live_market` or
#'   any of the "|"-separated `live_aliases`), ignoring case,
#'   punctuation and the word "APMC" (data.gov.in writes both "Agra APMC"
#'   and "APMC Azadpur"). Sub-yards such as "Lasalgaon(Niphad)" stay
#'   separate markets.
#' * Live rows are used only for dates after CEDA's last date for that
#'   series, so the two sources never overlap or double-count.
#' * Rows without a positive modal price are dropped.
#' * Several rows for one market and day (different varieties, grades or
#'   lots) are combined into their median modal price. CEDA has no variety
#'   field, so this keeps both sources at the same level of detail.
#'
#' @param panel Output of [mp_load_panel()].
#' @param history CEDA prices with `series_id` ([mp_read_history()]).
#' @param live Live and manual prices ([mp_read_store()],
#'   [mp_read_agmarknet_dir()]).
#' @return A tibble with `series_id`, `date`, `modal_price` (rupees per
#'   quintal), `n_lots` and `source`.
#' @export
mp_series_daily <- function(panel, history = tibble::tibble(), live = tibble::tibble()) {
  hist_part <- if (nrow(history) > 0) {
    tibble::tibble(series_id = history$series_id, date = as.Date(history$date),
                   modal_price = history$modal_price, source = "ceda")
  } else empty_daily()

  live_part <- if (nrow(live) > 0) {
    key_live <- paste(norm_key(live$commodity), norm_key(live$state), market_key(live$market))
    pkeys <- panel_live_keys(panel)
    idx <- match(key_live, pkeys$key)
    keep <- !is.na(idx)
    tibble::tibble(series_id = pkeys$series_id[idx[keep]],
                   date = as.Date(live$arrival_date[keep]),
                   modal_price = live$modal_price[keep], source = "agmarknet")
  } else empty_daily()

  if (nrow(hist_part) > 0 && nrow(live_part) > 0) {
    last_hist <- hist_part |>
      dplyr::group_by(.data$series_id) |>
      dplyr::summarise(last_ceda = max(.data$date), .groups = "drop")
    live_part <- live_part |>
      dplyr::left_join(last_hist, by = "series_id") |>
      dplyr::filter(is.na(.data$last_ceda) | .data$date > .data$last_ceda) |>
      dplyr::select(-"last_ceda")
  }

  dplyr::bind_rows(hist_part, live_part) |>
    dplyr::filter(!is.na(.data$date), !is.na(.data$modal_price), .data$modal_price > 0) |>
    dplyr::group_by(.data$series_id, .data$date) |>
    dplyr::summarise(
      modal_price = stats::median(.data$modal_price),
      n_lots = dplyr::n(),
      source = dplyr::first(.data$source),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$series_id, .data$date)
}

#' Daily arrivals per panel series
#'
#' @param panel Output of [mp_load_panel()] (unused today; kept so the
#'   signature matches [mp_series_daily()] when live arrivals are added).
#' @param history CEDA quantities with `series_id` ([mp_read_history()]).
#' @return A tibble with `series_id`, `date` and `arrivals_tonnes`.
#' @export
mp_arrivals_daily <- function(panel, history = tibble::tibble()) {
  if (nrow(history) == 0) {
    return(tibble::tibble(series_id = character(), date = as.Date(character()),
                          arrivals_tonnes = numeric()))
  }
  history |>
    dplyr::filter(!is.na(.data$arrivals_tonnes), .data$arrivals_tonnes > 0) |>
    dplyr::group_by(.data$series_id, date = as.Date(.data$date)) |>
    dplyr::summarise(arrivals_tonnes = sum(.data$arrivals_tonnes), .groups = "drop") |>
    dplyr::arrange(.data$series_id, .data$date)
}

#' Turn daily observations into a regular weekly series
#'
#' Weeks start on Monday. Each week's value is the median (or `fun`) of the
#' days that reported. Then, per series:
#'
#' * **Implausible weeks** are blanked: a week more than `implausible`
#'   times above or below the centred 9-week running median is almost always
#'   a data entry error (rupees per kg typed as per quintal, an extra zero).
#'   The first and last weeks are never blanked, so a real shock that is
#'   still building is not deleted.
#' * **Repeated prices** (off unless `max_repeat` is set): a week that
#'   repeats the last reported price, once that price has been reported
#'   `max_repeat` times in a row (weeks with no report do not break the run),
#'   is marked `repeated`. Small markets often re-enter last week's price
#'   when nothing was traded. The week is kept in the series, so the history
#'   stays unbroken and the seasonal norm is still fitted on it, but
#'   [mp_india_latest()] does not treat it as a current reading, nor as one
#'   of the prices a credible norm must fall within.
#' * **Short gaps** of up to `max_gap` weeks are filled by straight-line
#'   interpolation on the log scale and marked `filled`. Longer gaps stay
#'   missing.
#'
#' @param daily Output of [mp_series_daily()] or [mp_arrivals_daily()].
#' @param value Name of the column to aggregate.
#' @param fun Weekly summary function.
#' @param max_gap Longest gap, in weeks, to interpolate.
#' @param implausible Ratio to the running median beyond which a week is
#'   treated as an error.
#' @param max_repeat Identical reports in a row before further repeats are
#'   marked `repeated` (`Inf`, the default, marks none).
#' @return A tibble with `series_id`, `week`, `value`, `n_days`, `filled`,
#'   `implausible` and `repeated`.
#' @export
mp_weekly_series <- function(daily, value = "modal_price", fun = stats::median,
                             max_gap = 3, implausible = 6, max_repeat = Inf) {
  if (nrow(daily) == 0) {
    return(tibble::tibble(series_id = character(), week = as.Date(character()),
                          value = numeric(), n_days = integer(),
                          filled = logical(), implausible = logical(),
                          repeated = logical()))
  }
  weekly <- daily |>
    dplyr::mutate(week = week_start(.data$date)) |>
    dplyr::group_by(.data$series_id, .data$week) |>
    dplyr::summarise(value = fun(.data[[value]]), n_days = dplyr::n(), .groups = "drop")

  parts <- lapply(split(weekly, weekly$series_id), function(s) {
    grid <- tibble::tibble(week = seq(min(s$week), max(s$week), by = 7))
    s <- dplyr::left_join(grid, s, by = "week")
    s$series_id <- s$series_id[!is.na(s$series_id)][1]
    s$n_days[is.na(s$n_days)] <- 0L

    s$implausible <- flag_implausible(s$value, implausible)
    s$value[s$implausible] <- NA
    s$repeated <- flag_repeats(s$value, max_repeat)

    filled <- fill_short_gaps(s$value, max_gap)
    s$filled <- is.na(s$value) & !is.na(filled)
    s$value <- filled
    s
  })
  dplyr::bind_rows(parts) |>
    dplyr::select("series_id", "week", "value", "n_days", "filled", "implausible", "repeated")
}

# TRUE for each reported week that repeats the last reported value, once
# that value has been reported more than `max_repeat` times in a row. Weeks
# with no report (NA) are skipped, not counted as a break.
flag_repeats <- function(x, max_repeat) {
  out <- rep(FALSE, length(x))
  if (is.infinite(max_repeat) && max_repeat > 0) return(out)
  if (is.na(max_repeat) || max_repeat < 1) stop("max_repeat must be at least 1.", call. = FALSE)
  last <- NA_real_
  run <- 0L
  for (i in seq_along(x)) {
    if (is.na(x[i])) next
    run <- if (!is.na(last) && x[i] == last) run + 1L else 1L
    last <- x[i]
    out[i] <- run > max_repeat
  }
  out
}

week_start <- function(date) {
  date - (as.integer(format(date, "%u")) - 1L)
}

flag_implausible <- function(x, factor) {
  out <- rep(FALSE, length(x))
  ok <- which(!is.na(x) & x > 0)
  if (length(ok) < 9) return(out)
  lx <- log(x[ok])
  med <- stats::runmed(lx, k = 9, endrule = "keep")
  bad <- abs(lx - med) > log(factor)
  bad[c(1, length(bad))] <- FALSE
  out[ok[bad]] <- TRUE
  out
}

fill_short_gaps <- function(x, max_gap) {
  na <- is.na(x)
  if (!any(na) || all(na)) return(x)
  runs <- rle(na)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1
  lx <- log(x)
  for (r in which(runs$values)) {
    if (runs$lengths[r] > max_gap || starts[r] == 1 || ends[r] == length(x)) next
    left <- starts[r] - 1
    right <- ends[r] + 1
    idx <- starts[r]:ends[r]
    lx[idx] <- stats::approx(c(left, right), lx[c(left, right)], xout = idx)$y
  }
  exp(lx)
}

empty_daily <- function() {
  tibble::tibble(series_id = character(), date = as.Date(character()),
                 modal_price = numeric(), source = character())
}
