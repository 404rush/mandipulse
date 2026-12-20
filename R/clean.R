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
