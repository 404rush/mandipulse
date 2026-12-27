#' Do the two history sources agree?
#'
#' A panel market's history comes from CEDA up to October 2025 and from
#' data.gov.in after that ([mp_series_daily()]); the two are never mixed.
#' But both sources cover the years in between (data.gov.in from 2022),
#' and they are built differently: CEDA has no variety field, data.gov.in
#' lists each variety and grade, and either may miss days the other has.
#' This builds a weekly series for each market from each source alone, in
#' the same way, and compares them on the weeks where both have a real
#' price.
#'
#' @param panel Output of [mp_load_panel()].
#' @param history CEDA prices ([mp_read_history()]).
#' @param live data.gov.in and other live prices ([mp_combine_prices()]).
#' @return One row per panel series and one for all (`series_id = "All"`):
#'   `weeks` (weeks both have), `median_gap` (median of data.gov.in over
#'   CEDA minus 1, so +0.05 means data.gov.in is 5% higher), `median_abs_gap`,
#'   `within_5`, `within_10` (shares of weeks within 5% and 10% of each
#'   other) and `change_cor` (the correlation of 4-week price changes in
#'   the two series).
#' @export
mp_source_check <- function(panel, history, live) {
  empty <- tibble::tibble(series_id = character(), commodity = character(), weeks = integer(),
                          median_gap = numeric(), median_abs_gap = numeric(),
                          within_5 = numeric(), within_10 = numeric(), change_cor = numeric())
  if (nrow(history) == 0 || nrow(live) == 0) return(empty)
  ceda <- mp_weekly_series(mp_series_daily(panel, history = history))
  ogd <- mp_weekly_series(mp_series_daily(panel, live = live))
  real <- function(w) w[!(w$filled %in% TRUE) & !is.na(w$value), c("series_id", "week", "value")]
  both <- dplyr::inner_join(real(ceda), real(ogd), by = c("series_id", "week"),
                            suffix = c("_ceda", "_ogd"))
  if (nrow(both) == 0) return(empty)
  both <- both[order(both$series_id, both$week), ]
  both$gap <- both$value_ogd / both$value_ceda - 1
  key <- paste(both$series_id, both$week)
  back <- match(paste(both$series_id, both$week - 28), key)
  both$ch_ceda <- log(both$value_ceda / both$value_ceda[back])
  both$ch_ogd <- log(both$value_ogd / both$value_ogd[back])
  summarise_gap <- function(x, id) {
    ok <- !is.na(x$ch_ceda) & !is.na(x$ch_ogd)
    tibble::tibble(
      series_id = id,
      commodity = if (id == "All") "All" else panel$commodity[match(id, panel$series_id)],
      weeks = nrow(x), median_gap = stats::median(x$gap),
      median_abs_gap = stats::median(abs(x$gap)),
      within_5 = mean(abs(x$gap) <= 0.05), within_10 = mean(abs(x$gap) <= 0.10),
      change_cor = if (sum(ok) >= 10 && stats::sd(x$ch_ceda[ok]) > 0 && stats::sd(x$ch_ogd[ok]) > 0)
        stats::cor(x$ch_ceda[ok], x$ch_ogd[ok]) else NA_real_
    )
  }
  rows <- lapply(split(both, both$series_id), function(x) summarise_gap(x, x$series_id[1]))
  dplyr::bind_rows(c(rows, list(summarise_gap(both, "All"))))
}
