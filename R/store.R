#' Save a cleaned snapshot as dated Parquet files
#'
#' The API only returns recent days, so history has to be built up by saving
#' every run. Files are written one per arrival date, as
#' `<dir>/arrival_date=YYYY-MM-DD/prices.parquet`. If a file for that date
#' already exists, the two are merged and the most recently fetched row wins,
#' so rerunning on the same day is safe.
#'
#' @param prices Output of [mp_clean_prices()].
#' @param dir Folder to write into.
#' @return Paths of the files written, so targets can track them.
#' @export
mp_write_snapshot <- function(prices, dir = "data/raw") {
  rlang::check_installed("nanoparquet")
  prices <- prices[!is.na(prices$arrival_date), ]
  dates <- sort(unique(prices$arrival_date))

  vapply(as.character(dates), function(d) {
    part <- prices[prices$arrival_date == as.Date(d), ]
    folder <- file.path(dir, paste0("arrival_date=", d))
    path <- file.path(folder, "prices.parquet")
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)

    if (file.exists(path)) {
      old <- read_part(path)
      part <- dplyr::bind_rows(part, old) |>
        dplyr::arrange(dplyr::desc(.data$fetched_at)) |>
        dplyr::distinct(dplyr::across(dplyr::all_of(.key_cols)), .keep_all = TRUE)
    }
    nanoparquet::write_parquet(as.data.frame(part), path)
    path
  }, character(1), USE.NAMES = FALSE)
}

#' Read every saved snapshot
#'
#' @param dir Folder written by [mp_write_snapshot()].
#' @return One tibble with all saved rows.
#' @export
mp_read_store <- function(dir = "data/raw") {
  files <- list.files(dir, pattern = "\\.parquet$", recursive = TRUE, full.names = TRUE)
  if (length(files) == 0) return(tibble::tibble())
  rlang::check_installed("nanoparquet")
  dplyr::bind_rows(lapply(files, read_part)) |>
    dplyr::arrange(.data$arrival_date, .data$commodity, .data$state, .data$market)
}

read_part <- function(path) {
  out <- tibble::as_tibble(nanoparquet::read_parquet(path))
  out$arrival_date <- as.Date(out$arrival_date)
  out
}
