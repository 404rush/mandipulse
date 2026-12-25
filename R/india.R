#' Daily prices for every market in India
#'
#' Turns all saved price records (backfill, daily feed and manual exports)
#' into one daily series per market and commodity, for the all-India view.
#' The panel ([mp_series_daily()]) stays the core of the system; this is the
#' wide view around it.
#'
#' A market is identified by commodity, state and market name, ignoring
#' case, punctuation and the word "APMC". Agmarknet renamed many markets
#' when it moved to a new portal in November 2025 ("Pimpalgaon" became
#' "APMC Pimpalgaon Baswant"). Two names are joined into one series when
#' all of these hold: same commodity, state and district; one name contains
#' the other; the old name stops reporting at most `max_link_gap` days
#' before the new one starts; and there is exactly one such candidate.
#' Anything less certain stays as two series.
#'
#' @param prices Output of [mp_combine_prices()].
#' @param commodities Commodities to keep.
#' @param max_link_gap Longest gap, in days, between an old and a new name.
#' @return A list with `daily` (`series_id`, `date`, `modal_price`, `n_lots`)
#'   and `info` (one row per series: `series_id`, `commodity`, `state`,
#'   `district`, `market` (latest name), `first_date`, `last_date`,
#'   `former_name`).
#' @export
mp_india_daily <- function(prices, commodities = mp_watchlist(), max_link_gap = 56) {
  empty <- list(
    daily = tibble::tibble(series_id = character(), date = as.Date(character()),
                           modal_price = numeric(), n_lots = integer()),
    info = tibble::tibble(series_id = character(), commodity = character(),
                          state = character(), district = character(), market = character(),
                          first_date = as.Date(character()), last_date = as.Date(character()),
                          former_name = character())
  )
  if (nrow(prices) == 0) return(empty)
  p <- prices[tolower(prices$commodity) %in% tolower(commodities) &
                !is.na(prices$arrival_date) & !is.na(prices$modal_price) &
                prices$modal_price > 0 & !is.na(prices$market) & !is.na(prices$state), ]
  if (nrow(p) == 0) return(empty)
  p$arrival_date <- as.Date(p$arrival_date)
  p$id <- paste(norm_key(p$commodity), norm_key(p$state), market_key(p$market), sep = "|")

  # One row per name: dates, the latest spelling and the usual district.
  p <- p[order(p$arrival_date), ]
  info <- p |>
    dplyr::group_by(.data$id) |>
    dplyr::summarise(
      commodity = dplyr::last(.data$commodity),
      state = dplyr::last(.data$state),
      district = names(which.max(table(.data$district))) %||% NA_character_,
      market = dplyr::last(.data$market),
      first_date = min(.data$arrival_date),
      last_date = max(.data$arrival_date),
      .groups = "drop"
    )
  info$key <- sub("^.*\\|", "", info$id)
  info$group <- paste(norm_key(info$commodity), norm_key(info$state), norm_key(info$district))

  # Join a name that stopped to the one name that replaced it.
  info$series_id <- info$id
  info$former_name <- NA_character_
  for (g in unique(info$group)) {
    rows <- which(info$group == g)
    if (length(rows) < 2) next
    for (a in rows) {
      cand <- rows[rows != a &
                     info$first_date[rows] > info$last_date[a] &
                     info$first_date[rows] - info$last_date[a] <= max_link_gap &
                     (vapply(info$key[rows], grepl, logical(1), x = info$key[a], fixed = TRUE) |
                        vapply(info$key[rows], function(k) grepl(info$key[a], k, fixed = TRUE),
                               logical(1)))]
      if (length(cand) != 1) next
      # The successor must not have its own predecessor already.
      if (sum(info$series_id == info$series_id[cand]) > 1) next
      info$series_id[a] <- info$series_id[cand]
      info$former_name[cand] <- info$market[a]
    }
  }
  # Follow chains (a renamed twice) to the newest name.
  repeat {
    nxt <- info$series_id[match(info$series_id, info$id)]
    if (identical(nxt, info$series_id)) break
    info$series_id <- nxt
  }
  p$series_id <- info$series_id[match(p$id, info$id)]

  daily <- p |>
    dplyr::group_by(.data$series_id, date = .data$arrival_date) |>
    dplyr::summarise(modal_price = stats::median(.data$modal_price), n_lots = dplyr::n(),
                     .groups = "drop")

  merged <- info |>
    dplyr::group_by(.data$series_id) |>
    dplyr::summarise(
      first_date = min(.data$first_date),
      former_name = paste(stats::na.omit(.data$former_name), collapse = "; "),
      .groups = "drop"
    )
  latest <- info[info$id == info$series_id, c("series_id", "commodity", "state", "district",
                                               "market", "last_date")]
  latest$market <- tidy_name(latest$market)
  latest$district <- tidy_name(latest$district)
  out_info <- dplyr::left_join(latest, merged, by = "series_id")
  out_info$former_name[out_info$former_name == ""] <- NA_character_
  out_info$former_name <- tidy_name(out_info$former_name)
  list(daily = daily,
       info = out_info[c("series_id", "commodity", "state", "district", "market",
                         "first_date", "last_date", "former_name")])
}

#' Latest reading for every market in India
#'
#' @param shocks Output of [mp_detect_shocks()] on the all-India weekly
#'   series.
#' @param info The `info` element of [mp_india_daily()].
#' @param max_age Markets whose latest reading is older than this many
#'   weeks (before the latest week anywhere) are left out.
#' @return One row per current market and commodity, most unusual first.
#'   A market whose norm lies outside every price it has reported gets
#'   status `"unreliable_norm"` and no signal. `norm_source` says whether
#'   the market's seasonal norm is its own or pooled from other markets
#'   ([mp_pooled_profiles()]).
#' @export
mp_india_latest <- function(shocks, info, max_age = 4) {
  cols <- c("series_id", "commodity", "state", "district", "market", "week", "value",
            "norm_value", "pct_vs_norm", "z", "signal", "direction", "confidence",
            "status", "norm_source", "weeks_since_data")
  if (nrow(shocks) == 0) {
    return(tibble::tibble(
      series_id = character(), commodity = character(), state = character(),
      district = character(), market = character(), week = as.Date(character()),
      value = numeric(), norm_value = numeric(), pct_vs_norm = numeric(), z = numeric(),
      signal = character(), direction = character(), confidence = character(),
      status = character(), norm_source = character(), weeks_since_data = integer()
    ))
  }
  as_of <- max(shocks$week)
  # A repeated price (see mp_weekly_series(max_repeat)) is not a new reading.
  repeated <- if ("repeated" %in% names(shocks)) shocks$repeated %in% TRUE else FALSE
  reported <- !is.na(shocks$value) & !(shocks$filled %in% TRUE) & !repeated
  latest <- shocks[reported, ] |>
    dplyr::group_by(.data$series_id) |>
    dplyr::slice_max(.data$week, n = 1, with_ties = FALSE) |>
    dplyr::ungroup()
  latest$weeks_since_data <- as.integer(as_of - latest$week) %/% 7L
  if (!"norm_source" %in% names(latest)) latest$norm_source <- NA_character_
  latest <- latest[latest$weeks_since_data <= max_age, ]
  # With two or three years of history the seasonal pattern is noisy, and a
  # norm can land outside every price the market has reported. Such a norm
  # is not credible: mark it, so it is left out of signals and tables.
  seen <- shocks[reported, ]
  rng <- tapply(seen$value, seen$series_id, range, simplify = FALSE)
  lo <- vapply(rng[latest$series_id], `[`, numeric(1), 1)
  hi <- vapply(rng[latest$series_id], `[`, numeric(1), 2)
  odd <- latest$status %in% "ok" & !is.na(latest$norm_value) &
    (latest$norm_value < lo | latest$norm_value > hi)
  latest$status[odd] <- "unreliable_norm"
  latest$signal[odd] <- NA_character_
  latest$direction[odd] <- NA_character_
  out <- dplyr::left_join(latest, info[c("series_id", "commodity", "state", "district",
                                         "market")], by = "series_id")
  out <- out[cols]
  severity <- match(out$signal, c("alert", "watch", "normal"), nomatch = 4)
  out[order(out$commodity, severity, -abs(dplyr::coalesce(out$z, 0))), ]
}

#' Signals by state
#'
#' @param latest Output of [mp_india_latest()].
#' @param max_age Readings older than this many weeks do not count.
#' @return One row per commodity and state: markets with a current reading
#'   against a seasonal norm, how many are on alert or watch in each
#'   direction, and the median distance from normal.
#' @export
mp_india_states <- function(latest, max_age = 2) {
  cur <- latest[latest$status %in% "ok" & latest$weeks_since_data <= max_age, ]
  if (nrow(cur) == 0) {
    return(tibble::tibble(commodity = character(), state = character(), markets = integer(),
                          alerts_up = integer(), alerts_down = integer(),
                          watches_up = integer(), watches_down = integer(),
                          median_pct_vs_norm = numeric()))
  }
  cur |>
    dplyr::group_by(.data$commodity, .data$state) |>
    dplyr::summarise(
      markets = dplyr::n(),
      alerts_up = sum(.data$signal %in% "alert" & .data$z > 0),
      alerts_down = sum(.data$signal %in% "alert" & .data$z < 0),
      watches_up = sum(.data$signal %in% "watch" & .data$z > 0),
      watches_down = sum(.data$signal %in% "watch" & .data$z < 0),
      median_pct_vs_norm = stats::median(.data$pct_vs_norm, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(.data$commodity, dplyr::desc(.data$alerts_up + .data$alerts_down),
                   dplyr::desc(.data$markets))
}

# "Pattukottai(Uzhavar Sandhai )" -> "Pattukottai (Uzhavar Sandhai)";
# "New Grain Market , Panchkula" -> "New Grain Market, Panchkula".
tidy_name <- function(x) {
  x <- gsub("\\s+", " ", x)
  x <- gsub("\\s+([),])", "\\1", x)
  x <- gsub("\\(\\s+", "(", x)
  x <- gsub("([^ (])\\(", "\\1 (", x)
  x <- gsub(",(\\S)", ", \\1", x)
  trimws(x)
}
