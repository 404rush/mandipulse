#' Daily national price summary per commodity
#'
#' Uses the median of market modal prices, so a single mandi reporting an
#' odd number does not move the headline figure.
#'
#' @param prices A cleaned price tibble, usually [mp_read_store()].
#' @return One row per date and commodity with the number of reporting
#'   markets and the 10th, 50th and 90th percentile of modal prices.
#' @export
mp_daily_summary <- function(prices) {
  prices |>
    dplyr::filter(!is.na(.data$modal_price)) |>
    dplyr::group_by(.data$arrival_date, .data$commodity) |>
    dplyr::summarise(
      n_markets = dplyr::n_distinct(.data$state, .data$market),
      p10_modal = stats::quantile(.data$modal_price, 0.10, names = FALSE),
      median_modal = stats::median(.data$modal_price),
      p90_modal = stats::quantile(.data$modal_price, 0.90, names = FALSE),
      .groups = "drop"
    )
}
