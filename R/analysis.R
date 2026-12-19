#' Past shock episodes
#'
#' Groups consecutive flagged weeks in the same direction into episodes and
#' keeps those that reached alert level at least once. Because the baseline
#' only uses past data, this is the list of alarms the system would have
#' raised at the time: a quick track record to compare with what is known
#' about past price crises.
#'
#' @param shocks Output of [mp_detect_shocks()].
#' @return One row per episode: `series_id`, `direction`, `start`, `end`,
#'   `weeks`, `peak_week`, `peak_pct_vs_norm` and `peak_z`.
#' @export
mp_shock_episodes <- function(shocks) {
  s <- shocks[order(shocks$series_id, shocks$week), ]
  flagged <- s$signal %in% c("watch", "alert")
  key <- paste(s$series_id, ifelse(flagged, s$direction, "none"))
  new_run <- c(TRUE, key[-1] != key[-length(key)] |
                 as.numeric(diff(s$week)) != 7)
  s$episode <- cumsum(new_run)
  s <- s[flagged, ]
  if (nrow(s) == 0) {
    return(tibble::tibble(series_id = character(), direction = character(),
                          start = as.Date(character()), end = as.Date(character()),
                          weeks = integer(), peak_week = as.Date(character()),
                          peak_pct_vs_norm = numeric(), peak_z = numeric()))
  }
  s |>
    dplyr::group_by(.data$series_id, .data$episode) |>
    dplyr::filter(any(.data$signal == "alert")) |>
    dplyr::summarise(
      direction = dplyr::first(.data$direction),
      start = min(.data$week),
      end = max(.data$week),
      weeks = dplyr::n(),
      peak_week = .data$week[which.max(abs(.data$z))],
      peak_pct_vs_norm = .data$pct_vs_norm[which.max(abs(.data$z))],
      peak_z = .data$z[which.max(abs(.data$z))],
      .groups = "drop"
    ) |>
    dplyr::select(-"episode") |>
    dplyr::arrange(dplyr::desc(.data$start))
}

#' Write the weekly analysis outputs
#'
#' Only small tables are saved, so the repository does not grow by megabytes
#' every week: recent weeks for the charts, the latest reading per market,
#' breadth per commodity, past episodes and source coverage. The full
#' history is cheap to recompute.
#'
#' @param outputs Named list of data frames; each becomes `<name>.csv`.
#' @param dir Output folder.
#' @return Paths of the files written.
#' @export
mp_write_analysis <- function(outputs, dir = "data/analysis") {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  vapply(names(outputs), function(name) {
    df <- as.data.frame(outputs[[name]])
    num <- vapply(df, is.double, logical(1))
    df[num] <- lapply(df[num], round, digits = 4)
    path <- file.path(dir, paste0(name, ".csv"))
    utils::write.csv(df, path, row.names = FALSE, na = "")
    path
  }, character(1), USE.NAMES = FALSE)
}

#' Keep the last few weeks of each series
#'
#' @param shocks Output of [mp_detect_shocks()].
#' @param weeks Number of weeks to keep, counted back from the latest week.
#' @return The filtered rows.
#' @export
mp_recent <- function(shocks, weeks = 156) {
  if (nrow(shocks) == 0) return(shocks)
  shocks[shocks$week > max(shocks$week) - 7 * weeks, ]
}
