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

#' Widely reported price crises, for checking the detector
#'
#' Approximate months of national tomato, onion and potato price spikes
#' that were widely reported in the news. Edit
#' `inst/extdata/known_events.csv` to add more.
#'
#' @param path CSV file with `commodity`, `from`, `to` and `note`.
#' @return A tibble.
#' @export
mp_known_events <- function(path = system.file("extdata", "known_events.csv",
                                               package = "mandipulse")) {
  ev <- tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE))
  ev$from <- as.Date(ev$from)
  ev$to <- as.Date(ev$to)
  ev
}

#' How well each spike threshold catches known crises
#'
#' For each threshold, counts the share of market-level cases of known
#' crises (one per crisis and market of that commodity) that reach the
#' threshold, how many weeks after the crisis began they first do, and how
#' often the threshold is crossed outside any crisis (false alarms). Weeks
#' from two weeks before to four weeks after each crisis are left out of the
#' false-alarm count. Only upward moves of at least `min_pct` count.
#'
#' The defaults of [mp_detect_shocks()] were chosen with this table, so
#' these figures are in-sample: they show the trade-off, not a promise about
#' the next crisis.
#'
#' @param shocks Output of [mp_detect_shocks()] with default labels.
#' @param panel Output of [mp_load_panel()].
#' @param events Output of [mp_known_events()].
#' @param thresholds z-score thresholds to compare.
#' @param min_pct Smallest distance from the norm that counts.
#' @param since Ignore weeks before this date (early years are sparse).
#' @return One row per threshold.
#' @export
mp_event_check <- function(shocks, panel, events = mp_known_events(),
                           thresholds = c(1.5, 1.75, 2, 2.25, 2.5, 3),
                           min_pct = 0.15, since = "2008-01-01") {
  s <- shocks[shocks$status %in% "ok" & !is.na(shocks$z) &
                shocks$week >= as.Date(since), ]
  s$commodity <- panel$commodity[match(s$series_id, panel$series_id)]
  case <- rep(NA_character_, nrow(s))
  start <- rep(as.Date(NA), nrow(s))
  quiet <- rep(TRUE, nrow(s))
  for (i in seq_len(nrow(events))) {
    e <- events[i, ]
    same <- s$commodity == e$commodity
    during <- same & s$week >= e$from - 14 & s$week <= e$to
    case[during] <- paste(i, s$series_id[during])
    start[during] <- e$from
    quiet[same & s$week >= e$from - 14 & s$week <= e$to + 28] <- FALSE
  }
  big <- s$pct_vs_norm >= min_pct
  rows <- lapply(thresholds, function(th) {
    flag <- s$z >= th & big
    idx <- which(!is.na(case))
    by_case <- split(idx, case[idx])
    caught <- vapply(by_case, function(ix) any(flag[ix]), logical(1))
    delay <- vapply(by_case, function(ix) {
      f <- ix[flag[ix]]
      if (length(f) == 0) NA_real_ else as.numeric(s$week[f[1]] - start[f[1]]) / 7
    }, numeric(1))
    qf <- flag[quiet]
    starts <- sum(diff(c(FALSE, qf)) == 1)
    tibble::tibble(
      z_threshold = th,
      cases = length(by_case),
      share_caught = mean(caught),
      median_weeks_after_start = stats::median(delay, na.rm = TRUE),
      false_alarm_weeks_pct = 100 * mean(qf),
      false_alarms_per_market_year = starts / (sum(quiet) / 52)
    )
  })
  dplyr::bind_rows(rows)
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
    # p- and q-values can be tiny, so keep significant figures, not decimals.
    pval <- num & grepl("^granger_[pq]_", names(df))
    df[num & !pval] <- lapply(df[num & !pval], round, digits = 4)
    df[pval] <- lapply(df[pval], signif, digits = 3)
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
