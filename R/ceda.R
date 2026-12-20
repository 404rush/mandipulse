.ceda_base <- "https://api.ceda.ashoka.edu.in/v1"

#' Read the CEDA API key
#'
#' Register at <https://api.ceda.ashoka.edu.in/> to get a key, then put it in
#' `.Renviron` as `CEDA_API_KEY` locally, or as a GitHub repository secret.
#'
#' @return The key as a string. Errors if it is not set.
#' @export
mp_ceda_key <- function() {
  key <- Sys.getenv("CEDA_API_KEY")
  if (!nzchar(key)) {
    stop(
      "CEDA_API_KEY is not set. Register at https://api.ceda.ashoka.edu.in/ ",
      "and add the key to .Renviron or your GitHub repository secrets.",
      call. = FALSE
    )
  }
  key
}

#' Build a request to the CEDA Agri Market API
#'
#' CEDA rate-limits hard, so requests are throttled to one every `pause`
#' seconds and retried on 429 and 5xx responses, honouring `Retry-After`.
#'
#' @param path Endpoint path below `/v1`, such as `"agmarknet/prices"`.
#' @param body A list sent as JSON, or `NULL` for a GET request.
#' @param key CEDA API key.
#' @param pause Minimum seconds between requests.
#' @return An `httr2_request`.
#' @export
mp_ceda_request <- function(path, body = NULL, key = mp_ceda_key(), pause = 12) {
  req <- httr2::request(.ceda_base) |>
    httr2::req_url_path_append(path) |>
    httr2::req_auth_bearer_token(key) |>
    httr2::req_user_agent("mandipulse (https://github.com/404rush/mandipulse)") |>
    httr2::req_timeout(300) |>
    httr2::req_retry(
      max_tries = 5,
      is_transient = function(resp) {
        httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504)
      },
      backoff = function(i) 30 * i
    )
  if (pause > 0) {
    req <- httr2::req_throttle(req, rate = 1 / pause, realm = "ceda")
  }
  if (!is.null(body)) {
    req <- httr2::req_body_json(req, body, auto_unbox = TRUE)
  }
  req
}

#' Call a CEDA endpoint and return its data rows
#'
#' CEDA wraps results as `{"output": {"type": "success", "data": [...]}}`.
#' Any other type (for example "No data exists") gives an empty tibble, with
#' the server's message kept in the `"ceda_message"` attribute.
#'
#' @inheritParams mp_ceda_request
#' @return A tibble.
#' @export
mp_ceda_call <- function(path, body = NULL, key = mp_ceda_key(), pause = 12) {
  resp <- mp_ceda_request(path, body, key, pause) |> httr2::req_perform()
  payload <- httr2::resp_body_json(resp, simplifyVector = TRUE)
  out <- payload$output %||% payload
  if (!identical(out$type, "success") || length(out$data) == 0) {
    empty <- tibble::tibble()
    attr(empty, "ceda_message") <- out$message %||% "no data"
    return(empty)
  }
  tibble::as_tibble(out$data)
}

#' List CEDA's states and districts
#'
#' CEDA codes geography by Census 2011 state and district.
#'
#' @inheritParams mp_ceda_request
#' @return A tibble including `census_state_id`, `census_state_name`,
#'   `census_district_id` and `census_district_name`.
#' @export
mp_ceda_geographies <- function(key = mp_ceda_key(), pause = 12) {
  mp_ceda_call("agmarknet/geographies", key = key, pause = pause)
}

#' List markets that report a commodity in one district
#'
#' @param commodity_id CEDA commodity ID (Onion 23, Potato 24, Tomato 78).
#' @param state_id,district_id Census 2011 IDs from [mp_ceda_geographies()].
#' @param indicator `"price"` or `"quantity"`.
#' @inheritParams mp_ceda_request
#' @return A tibble with at least `market_id` and `market_name`.
#' @export
mp_ceda_markets <- function(commodity_id, state_id, district_id,
                            indicator = "price", key = mp_ceda_key(), pause = 12) {
  out <- mp_ceda_call(
    "agmarknet/markets",
    list(
      commodity_id = commodity_id, state_id = state_id,
      district_id = district_id, indicator = indicator
    ),
    key = key, pause = pause
  )
  if (nrow(out) > 0 && !"market_name" %in% names(out) && "name" %in% names(out)) {
    out$market_name <- out$name
  }
  out
}

#' Fetch a daily price or arrivals series from CEDA
#'
#' CEDA's arrivals endpoint only answers wide date ranges, so always ask for
#' the full period you want in one call rather than in short windows.
#'
#' @param indicator `"prices"` or `"quantities"`.
#' @param commodity_id,state_id CEDA IDs.
#' @param district_id One or more Census district IDs, or `NULL` for the
#'   state level.
#' @param from,to Dates or `"YYYY-MM-DD"` strings.
#' @inheritParams mp_ceda_request
#' @return The raw rows as a tibble.
#' @export
mp_ceda_series <- function(indicator = c("prices", "quantities"), commodity_id,
                           state_id, district_id = NULL, from = "2001-01-01",
                           to = Sys.Date(), key = mp_ceda_key(), pause = 12) {
  indicator <- match.arg(indicator)
  body <- list(
    commodity_id = commodity_id, state_id = state_id,
    from_date = format(as.Date(from)), to_date = format(as.Date(to))
  )
  if (!is.null(district_id)) {
    # as.list() keeps a single ID as a JSON array, which the API expects.
    body$district_id <- as.list(as.integer(district_id))
  }
  mp_ceda_call(paste0("agmarknet/", indicator), body, key = key, pause = pause)
}

#' Tidy CEDA price rows
#'
#' @param rows Output of [mp_ceda_series()] with `indicator = "prices"`.
#' @return A tibble with `date`, `market_id`, `min_price`, `max_price` and
#'   `modal_price` (rupees per quintal). CEDA sends timestamps at midnight
#'   UTC; only the calendar date is kept.
#' @export
mp_ceda_parse_prices <- function(rows) {
  if (nrow(rows) == 0) {
    return(tibble::tibble(
      date = as.Date(character()), market_id = integer(),
      min_price = numeric(), max_price = numeric(), modal_price = numeric()
    ))
  }
  need <- c("date", "market_id", "modal_price")
  missing <- setdiff(need, names(rows))
  if (length(missing) > 0) {
    stop("CEDA price rows lack: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  num <- function(x) suppressWarnings(as.numeric(x))
  tibble::tibble(
    date = as.Date(substr(as.character(rows$date), 1, 10)),
    market_id = as.integer(rows$market_id),
    min_price = num(rows$min_price %||% NA),
    max_price = num(rows$max_price %||% NA),
    modal_price = num(rows$modal_price)
  )
}

#' Tidy CEDA arrival rows
#'
#' @param rows Output of [mp_ceda_series()] with `indicator = "quantities"`.
#' @return A tibble with `date`, `market_id` and `arrivals_tonnes`.
#' @export
mp_ceda_parse_quantities <- function(rows) {
  if (nrow(rows) == 0) {
    return(tibble::tibble(
      date = as.Date(character()), market_id = integer(),
      arrivals_tonnes = numeric()
    ))
  }
  qty_col <- intersect(
    c("quantity", "arrival", "arrivals", "total_quantity", "value"),
    names(rows)
  )
  if (length(qty_col) == 0) {
    stop("Cannot find the quantity column in CEDA rows. Columns: ",
         paste(names(rows), collapse = ", "), call. = FALSE)
  }
  tibble::tibble(
    date = as.Date(substr(as.character(rows$date), 1, 10)),
    market_id = as.integer(rows$market_id),
    arrivals_tonnes = suppressWarnings(as.numeric(rows[[qty_col[1]]]))
  )
}

#' Download CEDA history for every market in a resolved panel
#'
#' Makes one call per commodity, district and indicator over the full date
#' range, keeps only the panel's markets, and saves one Parquet file per
#' call under `dir/prices/` and `dir/quantities/`. Files that already exist
#' are skipped unless `refresh = TRUE`, so an interrupted run can resume.
#'
#' @param panel Output of [mp_resolve_panel()].
#' @param from,to Date range.
#' @param dir Output folder.
#' @param refresh Re-download files that already exist.
#' @inheritParams mp_ceda_request
#' @return Paths of the files written or kept.
#' @export
mp_ceda_backfill <- function(panel, from = "2001-01-01", to = Sys.Date(),
                             dir = "data/history", refresh = FALSE,
                             key = mp_ceda_key(), pause = 12) {
  need <- c("series_id", "ceda_commodity_id", "census_state_id",
            "census_district_id", "market_id")
  missing <- setdiff(need, names(panel))
  if (length(missing) > 0) {
    stop("Panel is not resolved (missing ", paste(missing, collapse = ", "),
         "). Run mp_resolve_panel() first.", call. = FALSE)
  }
  rlang::check_installed("nanoparquet")

  groups <- unique(panel[c("ceda_commodity_id", "census_state_id", "census_district_id")])
  paths <- character()

  for (g in seq_len(nrow(groups))) {
    grp <- groups[g, ]
    members <- panel[
      panel$ceda_commodity_id == grp$ceda_commodity_id &
        panel$census_state_id == grp$census_state_id &
        panel$census_district_id == grp$census_district_id,
      c("series_id", "market_id")
    ]
    for (indicator in c("prices", "quantities")) {
      path <- file.path(dir, indicator, sprintf(
        "c%d_s%d_d%d.parquet", as.integer(grp$ceda_commodity_id),
        as.integer(grp$census_state_id), as.integer(grp$census_district_id)
      ))
      if (file.exists(path) && !refresh) {
        paths <- c(paths, path)
        next
      }
      rows <- mp_ceda_series(
        indicator, grp$ceda_commodity_id, grp$census_state_id,
        grp$census_district_id, from, to, key = key, pause = pause
      )
      parsed <- if (indicator == "prices") {
        mp_ceda_parse_prices(rows)
      } else {
        mp_ceda_parse_quantities(rows)
      }
      parsed <- dplyr::inner_join(parsed, members, by = "market_id")
      message(sprintf("%-10s %-28s %7d rows", indicator,
                      paste(members$series_id, collapse = ","), nrow(parsed)))
      if (nrow(parsed) == 0) {
        message("  nothing saved: ", attr(rows, "ceda_message") %||% "no rows for panel markets")
        next
      }
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      nanoparquet::write_parquet(as.data.frame(parsed), path)
      paths <- c(paths, path)
    }
  }
  paths
}

#' Read saved CEDA history
#'
#' @param dir Folder written by [mp_ceda_backfill()].
#' @param indicator `"prices"` or `"quantities"`.
#' @return One tibble, or an empty one if nothing has been downloaded yet.
#' @export
mp_read_history <- function(dir = "data/history", indicator = c("prices", "quantities")) {
  indicator <- match.arg(indicator)
  files <- list.files(file.path(dir, indicator), pattern = "\\.parquet$", full.names = TRUE)
  if (length(files) == 0) return(tibble::tibble())
  rlang::check_installed("nanoparquet")
  out <- dplyr::bind_rows(lapply(files, function(f) {
    tibble::as_tibble(nanoparquet::read_parquet(f))
  }))
  out$date <- as.Date(out$date)
  out
}
