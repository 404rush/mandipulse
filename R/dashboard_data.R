#' Where the dashboard and API read their data
#'
#' Either a local `data` folder or a URL serving one. By default this is the
#' project's GitHub repository, so a hosted dashboard or API always shows
#' the latest weekly analysis without being redeployed. Set the
#' `MANDIPULSE_DATA` environment variable to change it, for example to
#' `"data"` when running from a local clone.
#'
#' @return A path or URL.
#' @export
mp_data_source <- function() {
  src <- Sys.getenv("MANDIPULSE_DATA")
  if (nzchar(src)) src else "https://raw.githubusercontent.com/404rush/mandipulse/main/data"
}

#' Load the weekly analysis tables
#'
#' Reads the tables written by the weekly pipeline (`data/analysis/`) and
#' the market panel. Results are cached for `ttl` seconds per source, so a
#' dashboard or API serving many requests reads the files once an hour.
#'
#' @param source Output of [mp_data_source()], a folder or URL.
#' @param ttl Cache lifetime in seconds. Use 0 to force a reload.
#' @return A list of tibbles (`latest`, `recent`, `forecasts`, `spillovers`,
#'   `ripple`, `accuracy`, `breadth`, `episodes`, `panel`) plus `as_of`
#'   (the latest data week), `source` and `loaded_at`.
#' @export
mp_load_dashboard <- function(source = mp_data_source(), ttl = 3600) {
  hit <- .dash_cache[[source]]
  if (!is.null(hit) && ttl > 0 &&
      difftime(Sys.time(), hit$loaded_at, units = "secs") < ttl) {
    return(hit)
  }
  get <- function(name, dates = character()) {
    path <- if (grepl("^https?://", source)) {
      paste0(sub("/$", "", source), "/analysis/", name, ".csv")
    } else file.path(source, "analysis", paste0(name, ".csv"))
    df <- tryCatch(
      utils::read.csv(path, stringsAsFactors = FALSE, na.strings = ""),
      error = function(e) data.frame(),
      warning = function(w) data.frame()
    )
    for (d in intersect(dates, names(df))) df[[d]] <- as.Date(df[[d]])
    tibble::as_tibble(df)
  }
  out <- list(
    latest = get("latest_prices", c("week", "as_of")),
    recent = get("recent_prices", "week"),
    forecasts = get("forecasts", c("origin", "target_week")),
    spillovers = get("spillovers"),
    ripple = get("ripple_watch"),
    accuracy = get("forecast_accuracy"),
    breadth = get("breadth"),
    episodes = get("price_episodes", c("start", "end", "peak_week")),
    panel = mp_panel()
  )
  if (nrow(out$latest) == 0) {
    stop("No analysis tables found at ", source,
         ". Run the weekly pipeline first, or set MANDIPULSE_DATA.", call. = FALSE)
  }
  out$as_of <- max(out$latest$week, na.rm = TRUE)
  out$source <- source
  out$loaded_at <- Sys.time()
  .dash_cache[[source]] <- out
  out
}

.dash_cache <- new.env(parent = emptyenv())
