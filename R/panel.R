#' The panel of markets the analysis tracks
#'
#' A fixed set of major producing and consuming mandis for each commodity,
#' the way the government's own early-warning portal (MIEWS) watches both
#' ends of the supply chain. Edit `inst/extdata/panel.csv`, or pass your own
#' file, to change it.
#'
#' Columns: `series_id`, `commodity`, `ceda_commodity_id`, `role`
#' (producer or consumer), `census_state` and `census_district` (Census 2011
#' names, as CEDA uses them; leave the district blank to search the whole
#' state), `ceda_market` (market name in CEDA), and `live_state` and
#' `live_market` (names as data.gov.in spells them).
#'
#' @param path CSV file. Defaults to the panel shipped with the package.
#' @return A tibble.
#' @export
mp_panel <- function(path = system.file("extdata", "panel.csv", package = "mandipulse")) {
  panel <- tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE,
                                             na.strings = c("", "NA")))
  need <- c("series_id", "commodity", "ceda_commodity_id", "role", "census_state",
            "census_district", "ceda_market", "live_state", "live_market")
  missing <- setdiff(need, names(panel))
  if (length(missing) > 0) {
    stop("Panel file lacks: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  if (anyDuplicated(panel$series_id)) {
    stop("Duplicate series_id in panel: ",
         paste(unique(panel$series_id[duplicated(panel$series_id)]), collapse = ", "),
         call. = FALSE)
  }
  panel
}

#' The current panel, with CEDA IDs where they are still valid
#'
#' Starts from the panel file, so edits such as a corrected `live_market`
#' take effect at once, then adds the IDs saved by [mp_resolve_panel()] for
#' every series whose CEDA-facing columns (commodity, Census state and
#' district, CEDA market name) have not changed since. Series that changed
#' get missing IDs until they are resolved again.
#'
#' @param resolved_path Where [mp_resolve_panel()] output is saved.
#' @param panel The current panel.
#' @return A tibble.
#' @export
mp_load_panel <- function(resolved_path = "data/history/panel_resolved.csv",
                          panel = mp_panel()) {
  if (!file.exists(resolved_path)) return(panel)
  resolved <- tibble::as_tibble(utils::read.csv(resolved_path, stringsAsFactors = FALSE,
                                                na.strings = c("", "NA")))
  ceda_cols <- c("series_id", "ceda_commodity_id", "census_state",
                 "census_district", "ceda_market")
  id_cols <- c("census_state_id", "census_district_id", "ceda_district_name",
               "market_id", "ceda_market_name")
  if (!all(c(ceda_cols, id_cols) %in% names(resolved))) return(panel)
  sig <- function(df) do.call(paste, c(lapply(df[ceda_cols], as.character), sep = "|"))
  still_valid <- resolved[sig(resolved) %in% sig(panel), c("series_id", id_cols)]
  dplyr::left_join(panel, still_valid, by = "series_id")
}

#' Match panel names to CEDA's numeric IDs
#'
#' States and districts are matched to CEDA's Census 2011 names, and markets
#' to the markets CEDA lists for that commodity and district. Matching
#' ignores case, spaces and punctuation. When the district is blank, every
#' district in the state is searched. All problems are reported together,
#' with the closest names CEDA has, so one run shows everything to fix.
#'
#' @param panel Output of [mp_panel()].
#' @param geographies Output of [mp_ceda_geographies()].
#' @param markets_fn Function of `(commodity_id, state_id, district_id)`
#'   returning a tibble with `market_id` and `market_name`. Results are
#'   cached, so each combination is requested once.
#' @return `panel` with `census_state_id`, `census_district_id`,
#'   `ceda_district_name`, `market_id` and `ceda_market_name` added. The
#'   original columns are left as they were, so a saved resolved panel can
#'   be compared with the panel file to see if it needs resolving again.
#' @export
mp_resolve_panel <- function(panel, geographies = mp_ceda_geographies(),
                             markets_fn = function(c, s, d) mp_ceda_markets(c, s, d)) {
  cache <- new.env()
  get_markets <- function(cid, sid, did) {
    k <- paste(cid, sid, did)
    if (is.null(cache[[k]])) cache[[k]] <- markets_fn(cid, sid, did)
    cache[[k]]
  }

  geo <- unique(geographies[c("census_state_id", "census_state_name",
                              "census_district_id", "census_district_name")])
  problems <- character()
  out <- panel
  out$census_state_id <- NA_integer_
  out$census_district_id <- NA_integer_
  out$ceda_district_name <- NA_character_
  out$market_id <- NA_integer_
  out$ceda_market_name <- NA_character_

  for (i in seq_len(nrow(panel))) {
    row <- panel[i, ]
    sid <- unique(geo$census_state_id[norm_key(geo$census_state_name) == norm_key(row$census_state)])
    if (length(sid) != 1) {
      problems <- c(problems, sprintf("%s: state '%s' not found. Closest: %s",
        row$series_id, row$census_state, closest(row$census_state, geo$census_state_name)))
      next
    }
    in_state <- geo[geo$census_state_id == sid, ]

    if (is.na(row$census_district)) {
      districts <- unique(in_state[c("census_district_id", "census_district_name")])
    } else {
      districts <- unique(in_state[norm_key(in_state$census_district_name) ==
                                     norm_key(row$census_district),
                                   c("census_district_id", "census_district_name")])
      if (nrow(districts) == 0) {
        problems <- c(problems, sprintf("%s: district '%s' not found in %s. Closest: %s",
          row$series_id, row$census_district, row$census_state,
          closest(row$census_district, in_state$census_district_name)))
        next
      }
    }

    hits <- list()
    for (d in seq_len(nrow(districts))) {
      mk <- get_markets(row$ceda_commodity_id, sid, districts$census_district_id[d])
      if (nrow(mk) == 0) next
      m <- match_name(row$ceda_market, mk$market_name)
      if (length(m) > 0) {
        hits[[length(hits) + 1]] <- tibble::tibble(
          census_district_id = districts$census_district_id[d],
          census_district_name = districts$census_district_name[d],
          market_id = as.integer(mk$market_id[m]),
          market_name = mk$market_name[m]
        )
      }
    }
    hits <- dplyr::bind_rows(hits)

    if (nrow(hits) != 1) {
      detail <- if (nrow(hits) == 0) "no match" else paste("several matches:",
        paste0(hits$market_name, " (", hits$census_district_name, ")", collapse = "; "))
      problems <- c(problems, sprintf("%s: market '%s' in %s, %s",
        row$series_id, row$ceda_market, row$census_state, detail))
      next
    }
    out$census_state_id[i] <- as.integer(sid)
    out$census_district_id[i] <- as.integer(hits$census_district_id)
    out$ceda_district_name[i] <- hits$census_district_name
    out$market_id[i] <- hits$market_id
    out$ceda_market_name[i] <- hits$market_name
  }

  if (length(problems) > 0) {
    stop("Could not resolve ", length(problems), " panel row(s):\n- ",
         paste(problems, collapse = "\n- "), call. = FALSE)
  }
  out
}

#' Check which panel series have data from each source
#'
#' Useful after adding markets: a series with no live rows usually means
#' `live_market` is spelled differently on data.gov.in. The `candidates`
#' column lists live market names in the same state that contain the panel
#' name, to help fix it.
#'
#' @param panel Output of [mp_panel()] or [mp_load_panel()].
#' @param live Live price rows ([mp_read_store()] output).
#' @param history CEDA price rows ([mp_read_history()] output).
#' @return One row per series.
#' @export
mp_panel_coverage <- function(panel, live = tibble::tibble(), history = tibble::tibble()) {
  live_keys <- if (nrow(live) > 0) {
    paste(norm_key(live$commodity), norm_key(live$state), market_key(live$market))
  } else character()
  pkeys <- panel_live_keys(panel)

  rows <- lapply(seq_len(nrow(panel)), function(i) {
    p <- panel[i, ]
    hit <- live_keys %in% pkeys$key[pkeys$series_id == p$series_id]
    cand <- character()
    if (nrow(live) > 0) {
      same <- norm_key(live$state) == norm_key(p$live_state) &
        norm_key(live$commodity) == norm_key(p$commodity) &
        grepl(market_key(p$live_market), market_key(live$market), fixed = TRUE)
      cand <- setdiff(unique(live$market[same]), live$market[hit])
    }
    h <- if (nrow(history) > 0 && "series_id" %in% names(history)) {
      history[history$series_id == p$series_id, ]
    } else tibble::tibble(date = as.Date(character()))
    tibble::tibble(
      series_id = p$series_id,
      live_rows = sum(hit),
      live_last_date = if (any(hit)) max(live$arrival_date[hit], na.rm = TRUE) else as.Date(NA),
      history_rows = nrow(h),
      history_first_date = if (nrow(h) > 0) min(h$date) else as.Date(NA),
      history_last_date = if (nrow(h) > 0) max(h$date) else as.Date(NA),
      candidates = paste(cand, collapse = "; ")
    )
  })
  dplyr::bind_rows(rows)
}

norm_key <- function(x) gsub("[^a-z0-9]", "", tolower(x))

# Every live name a panel series answers to: `live_market` plus the
# "|"-separated `live_aliases` (names change, as when Agmarknet moved to its
# new portal in November 2025 and "Bangalore" became "Bengaluru APMC").
panel_live_keys <- function(panel) {
  aliases <- if ("live_aliases" %in% names(panel)) panel$live_aliases else rep(NA, nrow(panel))
  names_list <- Map(function(m, a) {
    extra <- if (is.na(a) || !nzchar(a)) character() else trimws(strsplit(a, "|", fixed = TRUE)[[1]])
    unique(c(m, extra))
  }, panel$live_market, aliases)
  n <- lengths(names_list)
  tibble::tibble(
    series_id = rep(panel$series_id, n),
    key = paste(rep(norm_key(panel$commodity), n), rep(norm_key(panel$live_state), n),
                market_key(unlist(names_list)))
  )
}

# Market names for matching: as norm_key(), but without the word "APMC",
# which data.gov.in adds before or after some names.
market_key <- function(x) norm_key(gsub("\\bapmc\\b", "", tolower(x)))

match_name <- function(target, names) {
  exact <- which(norm_key(names) == norm_key(target))
  if (length(exact) > 0) return(exact[1])
  partial <- which(grepl(norm_key(target), norm_key(names), fixed = TRUE))
  if (length(partial) == 1) return(partial)
  integer()
}

closest <- function(x, choices) {
  choices <- unique(choices)
  d <- utils::adist(norm_key(x), norm_key(choices))[1, ]
  paste(utils::head(choices[order(d)], 3), collapse = ", ")
}
