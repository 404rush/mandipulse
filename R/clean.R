#' Clean raw mandi price records
#'
#' * squashes stray whitespace in text fields
#' * parses `arrival_date` (dd/mm/yyyy or yyyy-mm-dd) to Date
#' * parses prices to numbers, dropping thousands separators
#' * removes duplicate rows for the same market, commodity, variety and
#'   grade on the same day
#' * flags rows where min <= modal <= max does not hold, rather than
#'   dropping them, because that is a data quality signal worth keeping
#'
#' Prices are in rupees per quintal, as Agmarknet reports them.
#'
#' @param raw Output of [mp_fetch_all()] or [mp_parse_response()].
#' @param fetched_at When the data was downloaded. Stored for auditing.
#' @return A tibble with the columns in `.price_cols` plus `price_order_ok`
#'   and `fetched_at`.
#' @export
mp_clean_prices <- function(raw, fetched_at = Sys.time()) {
  names(raw) <- mp_clean_names(names(raw))
  missing <- setdiff(.price_cols, names(raw))
  if (length(missing) > 0) {
    stop("Missing column(s): ", paste(missing, collapse = ", "), call. = FALSE)
  }

  text_cols <- c("state", "district", "market", "commodity", "variety", "grade")
  price_cols <- c("min_price", "max_price", "modal_price")

  raw |>
    dplyr::select(dplyr::all_of(.price_cols)) |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(text_cols), squish),
      arrival_date = parse_arrival_date(.data$arrival_date),
      dplyr::across(dplyr::all_of(price_cols), parse_price)
    ) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(.key_cols)), .keep_all = TRUE) |>
    dplyr::mutate(
      price_order_ok = .data$min_price <= .data$modal_price &
        .data$modal_price <= .data$max_price,
      fetched_at = as.POSIXct(fetched_at, tz = "UTC")
    ) |>
    dplyr::arrange(.data$arrival_date, .data$commodity, .data$state, .data$market)
}

#' Keep only the commodities being tracked
#'
#' Matching ignores case, so "ONION" and "Onion" both count.
#'
#' @param prices A cleaned price tibble.
#' @param commodities Names to keep.
#' @return The filtered tibble.
#' @export
mp_keep_commodities <- function(prices, commodities = mp_watchlist()) {
  dplyr::filter(prices, tolower(.data$commodity) %in% tolower(commodities))
}

squish <- function(x) {
  x <- gsub("\\s+", " ", x)
  x <- trimws(x)
  x[x == ""] <- NA_character_
  x
}

parse_arrival_date <- function(x) {
  out <- as.Date(x, format = "%d/%m/%Y")
  iso <- is.na(out) & !is.na(x)
  out[iso] <- as.Date(x[iso], format = "%Y-%m-%d")
  out
}

parse_price <- function(x) {
  suppressWarnings(as.numeric(gsub("[,\\s]", "", x, perl = TRUE)))
}

#' Records and weeks left out of the analysis, and why
#'
#' One row per market, crop and rule, so anyone can check what was dropped:
#'
#' * `impossible_price`: records more than 10 times above or below the
#'   national median for the crop that day ([mp_combine_prices()]).
#' * `repeated_price`: weeks marked `repeated` by [mp_weekly_series()]
#'   (`max_repeat`; the all-India screen uses 3).
#'
#' @param prices Output of [mp_combine_prices()].
#' @param india_weekly Weekly all-India series from [mp_weekly_series()].
#' @param info `info` from [mp_india_daily()].
#' @param keep_weeks Only markets with a drop in the last `keep_weeks`
#'   weeks are listed, to keep the weekly file small.
#' @return A tibble: `rule`, `commodity`, `state`, `market`, `n` (records
#'   or weeks), `first`, `last` and `typical_price` (median of the dropped
#'   values, rupees per quintal).
#' @export
mp_data_quality <- function(prices, india_weekly = NULL, info = NULL, keep_weeks = 52) {
  empty <- tibble::tibble(rule = character(), commodity = character(), state = character(),
                          market = character(), n = integer(), first = as.Date(character()),
                          last = as.Date(character()), typical_price = numeric())
  out <- list(empty)
  bad <- attr(prices, "implausible")
  if (!is.null(bad) && nrow(bad) > 0) {
    out[[length(out) + 1]] <- tibble::as_tibble(bad) |>
      dplyr::mutate(modal_price = suppressWarnings(as.numeric(.data$modal_price))) |>
      dplyr::group_by(.data$commodity, .data$state, .data$market) |>
      dplyr::summarise(n = dplyr::n(), first = min(.data$arrival_date), last = max(.data$arrival_date),
                       typical_price = stats::median(.data$modal_price, na.rm = TRUE), .groups = "drop") |>
      dplyr::mutate(rule = "impossible_price")
  }
  if (!is.null(india_weekly) && "repeated" %in% names(india_weekly) && any(india_weekly$repeated)) {
    # Repeated weeks keep their (repeated) value, so it is the typical price.
    rep <- india_weekly[india_weekly$repeated, ]
    meta <- if (is.null(info)) NULL else info[match(rep$series_id, info$series_id), ]
    parts <- strsplit(rep$series_id, "|", fixed = TRUE)
    rep_tbl <- tibble::tibble(
      commodity = if (is.null(meta)) vapply(parts, `[`, "", 1) else meta$commodity,
      state = if (is.null(meta)) vapply(parts, `[`, "", 2) else meta$state,
      market = if (is.null(meta)) vapply(parts, `[`, "", 3) else meta$market,
      week = rep$week, value = rep$value
    )
    out[[length(out) + 1]] <- rep_tbl |>
      dplyr::group_by(.data$commodity, .data$state, .data$market) |>
      dplyr::summarise(n = dplyr::n(), first = min(.data$week), last = max(.data$week),
                       typical_price = stats::median(.data$value, na.rm = TRUE), .groups = "drop") |>
      dplyr::mutate(rule = "repeated_price")
  }
  res <- dplyr::bind_rows(out)
  res$n <- as.integer(res$n)
  if (nrow(res) > 0 && is.finite(keep_weeks)) res <- res[res$last > max(res$last) - 7 * keep_weeks, ]
  res$typical_price <- signif(res$typical_price, 4)
  res[order(res$rule, -res$n, res$commodity, res$state, res$market),
      c("rule", "commodity", "state", "market", "n", "first", "last", "typical_price")]
}
