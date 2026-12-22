#' Read the data.gov.in API key
#'
#' The key is read from the `DATA_GOV_IN_API_KEY` environment variable so it
#' never ends up in code or in git. Locally, put it in `.Renviron`; on GitHub,
#' store it as a repository secret.
#'
#' @return The key as a string. Errors if it is not set.
#' @export
mp_api_key <- function() {
  key <- Sys.getenv("DATA_GOV_IN_API_KEY")
  if (!nzchar(key)) {
    stop(
      "DATA_GOV_IN_API_KEY is not set. Add it to your .Renviron file ",
      "(see .Renviron.example) or to your GitHub repository secrets.",
      call. = FALSE
    )
  }
  key
}

#' Build a request for one page of the mandi price resource
#'
#' @param filters Named list of filters. Names are the data.gov.in field
#'   keys, for example `list(commodity = "Tomato", "state.keyword" = "Delhi")`.
#' @param offset Number of records to skip.
#' @param limit Records per page.
#' @param key API key. Defaults to [mp_api_key()].
#' @param resource Resource ID. Defaults to the daily mandi price resource.
#' @return An `httr2_request`.
#' @export
mp_request <- function(filters = list(), offset = 0, limit = 1000,
                       key = mp_api_key(), resource = resource_id()) {
  if (length(filters) > 0 && (is.null(names(filters)) || any(names(filters) == ""))) {
    stop("Every filter must be named.", call. = FALSE)
  }
  filter_params <- filters
  if (length(filters) > 0) {
    names(filter_params) <- paste0("filters[", names(filters), "]")
  }

  httr2::request(.base_url) |>
    httr2::req_url_path_append(resource) |>
    httr2::req_url_query(
      `api-key` = key,
      format = "json",
      offset = format(offset, scientific = FALSE),
      limit = format(limit, scientific = FALSE),
      !!!filter_params
    ) |>
    httr2::req_user_agent("mandipulse (https://github.com/404rush/mandipulse)") |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 4, backoff = function(i) 2^i) |>
    httr2::req_throttle(rate = 30 / 60)
}

#' Fetch one page of records
#'
#' @inheritParams mp_request
#' @return A list with `records` (a tibble of character columns) and
#'   `total` (the number of matching records on the server).
#' @export
mp_fetch_page <- function(filters = list(), offset = 0, limit = 1000,
                          key = mp_api_key(), resource = resource_id()) {
  resp <- mp_request(filters, offset, limit, key, resource) |>
    httr2::req_perform()
  body <- httr2::resp_body_json(resp, simplifyVector = TRUE)
  # data.gov.in can reply 200 with {"error": "Rate limit exceeded"} and no
  # records. Treating that as "no data" would silently lose a day.
  if (!is.null(body$error)) {
    stop("data.gov.in returned an error: ", paste(body$error, collapse = " "), call. = FALSE)
  }
  list(
    records = mp_parse_response(body),
    total = as.integer(body$total %||% NA_integer_)
  )
}

#' Fetch every record that matches a set of filters
#'
#' Pages through the results until the server's reported total is reached,
#' or until a page comes back short.
#'
#' @inheritParams mp_request
#' @param max_pages Safety limit on the number of pages.
#' @return A tibble of character columns, one row per record.
#' @export
mp_fetch_all <- function(filters = list(), limit = 1000, max_pages = 200,
                         key = mp_api_key(), resource = resource_id()) {
  pages <- list()
  offset <- 0
  total <- NA_integer_

  for (i in seq_len(max_pages)) {
    page <- mp_fetch_page(filters, offset, limit, key, resource)
    pages[[i]] <- page$records
    total <- page$total
    n <- nrow(page$records)
    offset <- offset + n
    if (n < limit || (!is.na(total) && offset >= total)) break
    if (i == max_pages) {
      warning("Stopped after max_pages = ", max_pages, "; data may be incomplete.",
              call. = FALSE)
    }
  }

  out <- dplyr::bind_rows(pages)
  if (!is.na(total) && nrow(out) < total) {
    warning("Fetched ", nrow(out), " of ", total, " records.", call. = FALSE)
  }
  out
}

#' Fetch today's records for each commodity on the watchlist
#'
#' One filtered query per commodity keeps downloads small.
#'
#' @param commodities Commodity names as Agmarknet spells them.
#' @param ... Passed on to [mp_fetch_all()].
#' @return A tibble of character columns.
#' @export
mp_fetch_watchlist <- function(commodities = mp_watchlist(), ...) {
  dplyr::bind_rows(lapply(commodities, function(x) {
    mp_fetch_all(filters = list(commodity = x), ...)
  }))
}

`%||%` <- function(x, y) if (is.null(x)) y else x
