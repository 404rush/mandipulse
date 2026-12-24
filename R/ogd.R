#' The data.gov.in resource with full Agmarknet history
#'
#' "Variety-wise Daily Market Prices Data of Commodity" holds the same
#' records as the daily feed, for every reporting mandi, going back many
#' years and updated daily. It has more markets than the daily feed (Kolar,
#' for example) and needs the same API key. Filters are case-sensitive
#' (`Commodity`, `Arrival_Date` as `dd-mm-yyyy`).
#'
#' @return The resource ID.
#' @export
mp_ogd_resource <- function() "35985678-0d79-46b4-9ed6-6f13308a1d24"

#' Fetch every record for one commodity and one day
#'
#' @param commodity Commodity name as Agmarknet spells it.
#' @param date A date.
#' @param key API key. Defaults to [mp_api_key()].
#' @param ... Passed on to [mp_fetch_all()].
#' @return Cleaned rows ([mp_clean_prices()] output). Zero rows means the
#'   server answered and had no records for that day.
#' @export
mp_fetch_ogd_day <- function(commodity, date, key = mp_api_key(), ...) {
  raw <- mp_fetch_all(
    filters = list(Commodity = commodity, Arrival_Date = format(as.Date(date), "%d-%m-%Y")),
    key = key, resource = mp_ogd_resource(), ...
  )
  if (nrow(raw) == 0) return(empty_prices())
  mp_clean_prices(raw)
}

#' Build and top up price history for every market from data.gov.in
#'
#' Fetches one commodity and one day per request, so every reporting mandi
#' is covered. Progress is saved as it goes, so the job can stop at any time
#' (a time budget, a rate limit, a network error) and carry on next run:
#'
#' * Data is stored as `<dir>/<commodity>/<YYYY-MM>.parquet`.
#' * `<dir>/fetched.csv` lists every commodity and day already fetched,
#'   with its record count. A day with no records (a holiday) is listed too.
#' * The last `refresh_days` are always fetched again, because mandis can
#'   report late. Then missing days are fetched, newest first, so the most
#'   useful data arrives first.
#'
#' @param start,end First and last day to cover.
#' @param commodities Commodities to fetch.
#' @param dir Output folder.
#' @param budget_minutes Stop starting new requests after this long.
#' @param refresh_days Recent days to fetch again on every run.
#' @param fetch_day Function that fetches one commodity and day (for tests).
#' @return Invisibly, a list with `fetched` (requests done), `remaining`
#'   (days still missing) and `stopped` (why the run ended).
#' @export
mp_ogd_backfill <- function(start = "2022-01-01", end = Sys.Date() - 1,
                            commodities = mp_watchlist(), dir = "data/ogd",
                            budget_minutes = 60, refresh_days = 14,
                            fetch_day = mp_fetch_ogd_day) {
  rlang::check_installed("nanoparquet")
  start <- as.Date(start)
  end <- as.Date(end)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  log <- read_fetch_log(dir)

  days <- seq(end, start, by = -1)
  todo <- expand.grid(date = days, commodity = commodities, stringsAsFactors = FALSE)
  todo <- tibble::as_tibble(todo)
  done <-paste(todo$commodity, todo$date) %in% paste(log$commodity, log$date)
  recent <- todo$date > end - refresh_days
  todo <- todo[recent | !done, ]
  # Recent days first, then the rest newest first.
  todo <- todo[order(!(todo$date > end - refresh_days), -as.numeric(todo$date)), ]

  deadline <- Sys.time() + budget_minutes * 60
  pending <- list()
  fetched <- 0L
  stopped <- "finished"

  flush <- function() {
    if (length(pending) == 0) return(invisible())
    new <- dplyr::bind_rows(lapply(pending, `[[`, "rows"))
    keys <- dplyr::bind_rows(lapply(pending, `[[`, "log"))
    write_ogd_months(new, keys, dir)
    log <<- dplyr::bind_rows(log[!paste(log$commodity, log$date) %in%
                                   paste(keys$commodity, keys$date), ], keys)
    log <<- log[order(log$commodity, log$date), ]
    utils::write.csv(log, file.path(dir, "fetched.csv"), row.names = FALSE)
    pending <<- list()
  }

  for (i in seq_len(nrow(todo))) {
    if (Sys.time() > deadline) {
      stopped <- "time budget reached"
      break
    }
    com <- todo$commodity[i]
    day <- todo$date[i]
    rows <- tryCatch(fetch_day(com, day), error = function(e) e)
    if (inherits(rows, "error")) {
      stopped <- paste("error:", conditionMessage(rows))
      break
    }
    rows <- rows[!is.na(rows$arrival_date) & rows$arrival_date == day, ]
    pending[[length(pending) + 1]] <- list(
      rows = rows,
      log = tibble::tibble(commodity = com, date = day, records = nrow(rows),
                           fetched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "UTC"))
    )
    fetched <- fetched + 1L
    if (length(pending) >= 50) flush()
  }
  flush()

  covered <- paste(todo$commodity, todo$date)[seq_len(fetched)]
  remaining <- sum(!paste(todo$commodity, todo$date) %in% covered &
                     !(todo$date > end - refresh_days))
  message(sprintf("OGD backfill: %d requests, %d commodity-days still missing, stopped: %s",
                  fetched, remaining, stopped))
  invisible(list(fetched = fetched, remaining = remaining, stopped = stopped))
}

#' Read the price history built by [mp_ogd_backfill()]
#'
#' @param dir Folder written by [mp_ogd_backfill()].
#' @return A tibble in the same shape as [mp_read_store()], or an empty
#'   tibble if nothing has been fetched yet.
#' @export
mp_read_ogd <- function(dir = "data/ogd") {
  files <- list.files(dir, pattern = "\\.parquet$", recursive = TRUE, full.names = TRUE)
  if (length(files) == 0) return(tibble::tibble())
  rlang::check_installed("nanoparquet")
  dplyr::bind_rows(lapply(files, read_part))
}

#' Combine live, manual and backfilled prices
#'
#' The daily feed and the backfill often hold the same record. Rows with
#' the same market, commodity, variety, grade and day are kept once, so a
#' day is not counted twice.
#'
#' A few mandis report impossible prices, such as Rs 0.01 or millions of
#' rupees per quintal. A record whose modal price is more than `implausible`
#' times above or below the median for that crop across India on that day
#' is dropped (on days with fewer than 5 records, the median for that crop
#' in that month is used). Real crises stay well inside this: in July and
#' August 2023, at the peak of the tomato crisis, 99.9% of tomato records
#' were within 2.6 times the national median for their day. About 0.3% of
#' all records are dropped.
#'
#' @param ... Data frames from [mp_read_store()], [mp_read_agmarknet_dir()]
#'   and [mp_read_ogd()].
#' @param implausible How far from the national median, as a factor, a
#'   price may be. `NULL` keeps every record.
#' @return One tibble. Attribute `"implausible"` holds the dropped records.
#' @export
mp_combine_prices <- function(..., implausible = 10) {
  all <- dplyr::bind_rows(...)
  if (nrow(all) == 0) return(all)
  all$arrival_date <- as.Date(all$arrival_date)
  key <- paste(norm_key(all$state), market_key(all$market), norm_key(all$commodity),
               norm_key(all$variety), norm_key(all$grade), all$arrival_date)
  all <- all[!duplicated(key), ]
  if (is.null(implausible)) return(all)
  bad <- implausible_price(all, implausible)
  out <- all[!bad, ]
  attr(out, "implausible") <- all[bad, ]
  out
}

# TRUE for records whose modal price is more than `factor` times away from
# the national median for that crop on that day (or month, on thin days).
implausible_price <- function(p, factor = 10, min_n = 5) {
  if (!"modal_price" %in% names(p) || nrow(p) == 0) return(logical(nrow(p)))
  x <- suppressWarnings(as.numeric(p$modal_price))
  ok <- !is.na(x) & x > 0 & !is.na(p$arrival_date)
  crop <- norm_key(p$commodity)
  ref <- tibble::tibble(i = which(ok), crop = crop[ok], day = p$arrival_date[ok],
                        month = format(p$arrival_date[ok], "%Y-%m"), x = x[ok])
  by_day <- ref |>
    dplyr::group_by(.data$crop, .data$day) |>
    dplyr::summarise(day_med = stats::median(.data$x), day_n = dplyr::n(), .groups = "drop")
  by_month <- ref |>
    dplyr::group_by(.data$crop, .data$month) |>
    dplyr::summarise(month_med = stats::median(.data$x), .groups = "drop")
  ref <- ref |>
    dplyr::left_join(by_day, by = c("crop", "day")) |>
    dplyr::left_join(by_month, by = c("crop", "month"))
  med <- ifelse(ref$day_n >= min_n, ref$day_med, ref$month_med)
  ratio <- ref$x / med
  bad <- logical(nrow(p))
  bad[ref$i] <- ratio > factor | ratio < 1 / factor
  bad
}

read_fetch_log <- function(dir) {
  path <- file.path(dir, "fetched.csv")
  if (!file.exists(path)) {
    return(tibble::tibble(commodity = character(), date = as.Date(character()),
                          records = integer(), fetched_at = character()))
  }
  log <- tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE))
  log$date <- as.Date(log$date)
  log
}

write_ogd_months <- function(rows, keys, dir) {
  keys$month <- format(keys$date, "%Y-%m")
  for (com in unique(keys$commodity)) {
    for (mon in unique(keys$month[keys$commodity == com])) {
      folder <- file.path(dir, norm_key(com))
      path <- file.path(folder, paste0(mon, ".parquet"))
      dir.create(folder, recursive = TRUE, showWarnings = FALSE)
      dates <- keys$date[keys$commodity == com & keys$month == mon]
      new <- rows[norm_key(rows$commodity) == norm_key(com) & rows$arrival_date %in% dates, ]
      old <- if (file.exists(path)) read_part(path) else empty_prices()[.ogd_cols]
      old <- old[!old$arrival_date %in% dates, ]
      out <- dplyr::bind_rows(old, new[.ogd_cols])
      if (nrow(out) == 0) {
        if (file.exists(path)) unlink(path)
        next
      }
      # Only data columns, in a fixed order: refetching an unchanged day
      # then rewrites an identical file, so git sees no change.
      out <- out[.ogd_cols]
      out <- out[order(out$arrival_date, out$state, out$district, out$market,
                       out$variety, out$grade, out$modal_price), ]
      nanoparquet::write_parquet(as.data.frame(out), path)
    }
  }
}

.ogd_cols <- c("state", "district", "market", "commodity", "variety", "grade",
               "arrival_date", "min_price", "max_price", "modal_price")

empty_prices <- function() {
  tibble::tibble(
    state = character(), district = character(), market = character(),
    commodity = character(), variety = character(), grade = character(),
    arrival_date = as.Date(character()), min_price = numeric(), max_price = numeric(),
    modal_price = numeric(), price_order_ok = logical(),
    fetched_at = as.POSIXct(character(), tz = "UTC")
  )
}
