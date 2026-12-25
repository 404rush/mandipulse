#' Health check: is MandiPulse still running and up to date?
#'
#' Reads the data the workflows write and, optionally, asks the public
#' pages whether they answer. Every check gives `ok` TRUE or FALSE and a
#' one-line `detail`, so a scheduled workflow can open a GitHub issue when
#' anything fails and nobody has to look by hand.
#'
#' Checks:
#'
#' * `daily_fetch`: newest folder in `data/raw` (the evening fetch), at most
#'   `max_age["daily_fetch"]` days old.
#' * `history_backfill`: newest day fetched by the data.gov.in backfill
#'   (`data/ogd/fetched.csv`).
#' * `weekly_analysis`: newest forecast origin in
#'   `data/analysis/forecasts.csv`. The origin is the Monday of the latest
#'   complete week, so up to 13 days is normal.
#' * `live_log`: newest entry in the permanent forecast log.
#' * One check per entry of `urls`: the page answers with HTTP status 200.
#'
#' @param dir Repository root.
#' @param today Date to measure ages from.
#' @param urls Named character vector of pages to request; empty to skip.
#' @param max_age Largest acceptable age, in days, per data check.
#' @return A data frame: `check`, `ok`, `value` (a date or HTTP status) and
#'   `detail`.
#' @export
mp_health_check <- function(dir = ".", today = Sys.Date(), urls = character(),
                            max_age = c(daily_fetch = 3, history_backfill = 4,
                                        weekly_analysis = 14, live_log = 14)) {
  path <- function(...) file.path(dir, "data", ...)
  newest <- list(
    daily_fetch = {
      d <- list.files(path("raw"), pattern = "^arrival_date=")
      if (length(d)) max(as.Date(sub("^arrival_date=", "", d))) else NA
    },
    history_backfill = newest_date(path("ogd", "fetched.csv"), "date"),
    weekly_analysis = newest_date(path("analysis", "forecasts.csv"), "origin"),
    live_log = newest_date(path("log", "forecasts.csv"), "logged_on")
  )
  rows <- lapply(names(newest), function(check) {
    last <- newest[[check]]
    if (is.na(last)) {
      return(data.frame(check = check, ok = FALSE, value = NA_character_,
                        detail = "No data found"))
    }
    age <- as.integer(as.Date(today) - last)
    limit <- max_age[[check]]
    data.frame(check = check, ok = age <= limit, value = format(last),
               detail = sprintf("Newest %s, %d days old (limit %d)", format(last), age, limit))
  })
  for (name in names(urls)) {
    status <- tryCatch(
      httr2::request(urls[[name]]) |>
        httr2::req_timeout(60) |>
        httr2::req_error(is_error = function(resp) FALSE) |>
        httr2::req_perform() |>
        httr2::resp_status(),
      error = function(e) NA_integer_
    )
    rows[[length(rows) + 1]] <- data.frame(
      check = name, ok = identical(as.integer(status), 200L),
      value = as.character(status),
      detail = if (is.na(status)) paste("No answer from", urls[[name]])
               else sprintf("HTTP %d from %s", status, urls[[name]])
    )
  }
  do.call(rbind, rows)
}

# Newest date in one column of a CSV file, or NA if the file is missing.
newest_date <- function(file, column) {
  if (!file.exists(file)) return(as.Date(NA))
  x <- utils::read.csv(file, stringsAsFactors = FALSE)
  if (!column %in% names(x) || nrow(x) == 0) return(as.Date(NA))
  d <- suppressWarnings(as.Date(x[[column]]))
  if (all(is.na(d))) as.Date(NA) else max(d, na.rm = TRUE)
}
