#' Mandi Pulse web API
#'
#' A plumber router serving the weekly analysis as JSON. Interactive
#' documentation is at `/__docs__/`.
#'
#' | Endpoint | What it returns |
#' |---|---|
#' | `GET /health` | Status, latest data week, data source, any tables that failed to load |
#' | `GET /markets` | The market panel with location and latest signal |
#' | `GET /latest?commodity=` | Latest reading per market vs its seasonal norm |
#' | `GET /alerts` | Markets on watch or alert now, and markets likely to follow |
#' | `GET /forecast?market=` | Forecasts 1 to 4 weeks ahead with 80% ranges |
#' | `GET /series?market=&weeks=` | Recent weekly prices, norm and signals |
#' | `GET /leaders?commodity=` | Which markets lead which |
#' | `GET /india?commodity=&state=&signal=` | Every market in India with a current reading |
#' | `GET /india/states?commodity=` | Watches and alerts per state |
#' | `GET /record?market=` | Every published forecast, and how it turned out |
#' | `GET /calibration?commodity=` | Backtest error and 80%-range coverage, ordinary and crisis weeks |
#'
#' Panel markets are identified by series ID, such as `onion_azadpur`;
#' all-India markets by `commodity|state|market`. Prices
#' are in rupees per kg.
#'
#' @param source,ttl Passed to [mp_load_dashboard()].
#' @return A `Plumber` router. Run it with `plumber::pr_run(mp_api())`.
#' @export
mp_api <- function(source = mp_data_source(), ttl = 3600) {
  rlang::check_installed("plumber")
  data <- function() mp_load_dashboard(source, ttl)

  route <- function(f) {
    function(req, res, ...) {
      tryCatch(f(data(), ...), mp_api_error = function(e) {
        res$status <- e$status
        list(error = conditionMessage(e))
      })
    }
  }

  json <- plumber::serializer_json(na = "null", digits = NA)

  plumber::pr() |>
    plumber::pr_set_serializer(json) |>
    # Tell browsers to treat every reply as the type it says it is, so an
    # error message that echoes a query can never be read as HTML.
    plumber::pr_filter("headers", function(req, res) {
      res$setHeader("X-Content-Type-Options", "nosniff")
      plumber::forward()
    }) |>
    plumber::pr_get("/health", route(function(d) mp_api_health(d)),
                    serializer = plumber::serializer_unboxed_json(na = "null", digits = NA),
                    comments = "Service status and the latest data week") |>
    plumber::pr_get("/markets", route(function(d) mp_api_markets(d)),
                    comments = "Markets tracked, with location and latest signal") |>
    plumber::pr_get("/latest", route(function(d, commodity = NULL) mp_api_latest(d, commodity)),
                    comments = "Latest price per market against its seasonal norm") |>
    plumber::pr_get("/alerts", route(function(d) mp_api_alerts(d)),
                    serializer = plumber::serializer_json(auto_unbox = TRUE, na = "null", digits = NA),
                    comments = "Markets on watch or alert, and markets likely to follow") |>
    plumber::pr_get("/forecast", route(function(d, market = NULL) mp_api_forecast(d, market)),
                    comments = "Forecasts 1 to 4 weeks ahead with 80% ranges") |>
    plumber::pr_get("/series", route(function(d, market = NULL, weeks = 104) {
      mp_api_series(d, market, weeks)
    }), comments = "Recent weekly prices, seasonal norm and signals for one market") |>
    plumber::pr_get("/leaders", route(function(d, commodity = NULL) mp_api_leaders(d, commodity)),
                    comments = "Pairs of markets where one reliably moves first") |>
    plumber::pr_get("/india", route(function(d, commodity = NULL, state = NULL, signal = NULL) {
      mp_api_india(d, commodity, state, signal)
    }), comments = "Every market in India with a current reading against its seasonal norm") |>
    plumber::pr_get("/india/states", route(function(d, commodity = NULL) {
      mp_api_india_states(d, commodity)
    }), comments = "Markets on watch or alert, per state") |>
    plumber::pr_get("/record", route(function(d, market = NULL) mp_api_record(d, market)),
                    comments = "Every published forecast, and how it turned out") |>
    plumber::pr_get("/calibration", route(function(d, commodity = NULL) {
      mp_api_calibration(d, commodity)
    }), comments = "Backtest error and 80%-range coverage, in ordinary and crisis weeks") |>
    plumber::pr_set_api_spec(function(spec) {
      spec$info$title <- "Mandi Pulse API"
      spec$info$description <- paste(
        "Weekly early-warning signals and forecasts for tomato, onion and potato",
        "wholesale prices in Indian mandis. Prices in rupees per kg."
      )
      spec$info$version <- as.character(utils::packageVersion("mandipulse"))
      spec
    })
}

#' API handlers
#'
#' The functions behind each [mp_api()] endpoint. They take the output of
#' [mp_load_dashboard()] and return data frames or lists, so they can be
#' tested and reused without a web server. Unknown markets or commodities
#' raise an error of class `mp_api_error` with an HTTP status.
#'
#' @param d Output of [mp_load_dashboard()].
#' @param commodity Optional commodity name (any case).
#' @param market A series ID such as `"onion_azadpur"`.
#' @param weeks Number of recent weeks.
#' @name mp_api_handlers
#' @return A data frame or list.
NULL

#' @rdname mp_api_handlers
#' @export
mp_api_health <- function(d) {
  list(
    status = "ok",
    latest_week = format(d$as_of),
    markets = nrow(d$panel),
    data_source = d$source,
    tables_missing = I(d$missing %||% character()),
    loaded_at = format(d$loaded_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    version = as.character(utils::packageVersion("mandipulse"))
  )
}

#' @rdname mp_api_handlers
#' @export
mp_api_markets <- function(d) {
  l <- d$latest[match(d$panel$series_id, d$latest$series_id), ]
  data.frame(
    market = d$panel$series_id,
    commodity = d$panel$commodity,
    name = d$panel$live_market,
    role = d$panel$role,
    lat = d$panel$lat,
    lon = d$panel$lon,
    latest_week = format(l$week),
    signal = l$signal,
    direction = l$direction
  )
}

#' @rdname mp_api_handlers
#' @export
mp_api_latest <- function(d, commodity = NULL) {
  l <- d$latest
  if (!is.null(commodity)) l <- l[tolower(l$commodity) == check_commodity(d, commodity), ]
  data.frame(
    market = l$series_id,
    commodity = l$commodity,
    name = l$market,
    role = l$role,
    week = format(l$week),
    price_rs_kg = round(l$value / 100, 2),
    normal_rs_kg = round(l$norm_value / 100, 2),
    pct_vs_normal = round(100 * l$pct_vs_norm, 1),
    z = round(l$z, 2),
    signal = l$signal,
    direction = l$direction,
    weeks_running = l$run_weeks,
    confidence = l$confidence,
    weeks_since_data = l$weeks_since_data,
    status = l$status
  )
}

#' @rdname mp_api_handlers
#' @export
mp_api_alerts <- function(d) {
  l <- mp_api_latest(d)
  current <- l[l$signal %in% c("watch", "alert") & l$weeks_since_data <= 2, ]
  r <- d$ripple
  likely <- if (nrow(r) == 0) data.frame() else data.frame(
    source = r$source,
    follower = r$follower,
    commodity = r$commodity,
    source_signal = r$source_signal,
    pass_through_pct = round(100 * r$pass_through),
    lag_weeks = r$lag_weeks,
    follower_pct_vs_normal = round(100 * r$follower_pct_vs_norm, 1)
  )
  list(latest_week = format(d$as_of), meaning = mp_alert_meaning(), alerts = current,
       likely_to_follow = likely)
}

#' @rdname mp_api_handlers
#' @export
mp_api_record <- function(d, market = NULL) {
  r <- d$record
  if (!is.null(market)) r <- r[r$series_id == check_market(d, market), ]
  r <- r[order(r$target_week, decreasing = TRUE), ]
  data.frame(
    market = r$series_id,
    published = format(r$logged_on),
    weeks_ahead = r$h,
    target_week = format(r$target_week),
    forecast_rs_kg = round(r$forecast / 100, 2),
    low_rs_kg = round(r$lo / 100, 2),
    high_rs_kg = round(r$hi / 100, 2),
    actual_rs_kg = round(r$actual / 100, 2),
    error = round(r$error, 4),
    no_change_error = round(r$naive_error, 4),
    in_range = r$in_range,
    status = r$status
  )
}

#' @rdname mp_api_handlers
#' @export
mp_api_calibration <- function(d, commodity = NULL) {
  c0 <- d$calibration
  if (!is.null(commodity)) {
    want <- if (identical(tolower(one_value(commodity, "commodity")), "all")) "all"
            else check_commodity(d, commodity)
    c0 <- c0[tolower(c0$commodity) == want, ]
  }
  data.frame(commodity = c0$commodity, weeks_ahead = c0$h, weeks = c0$weeks, forecasts = c0$n,
             typical_error = round(c0$mape, 4), in_range = round(c0$coverage, 4),
             below_range = round(c0$below, 4), above_range = round(c0$above, 4))
}

#' @rdname mp_api_handlers
#' @export
mp_api_forecast <- function(d, market = NULL) {
  f <- d$forecasts
  if (!is.null(market)) f <- f[f$series_id == check_market(d, market), ]
  data.frame(
    market = f$series_id,
    from_week = format(f$origin),
    weeks_ahead = f$h,
    target_week = format(f$target_week),
    forecast_rs_kg = round(f$forecast / 100, 2),
    low_rs_kg = round(f$lo / 100, 2),
    high_rs_kg = round(f$hi / 100, 2),
    model = f$model,
    note = ifelse(is.na(f$note), "", f$note),
    why = ifelse(is.na(f$why), "", f$why)
  )
}

#' @rdname mp_api_handlers
#' @export
mp_api_series <- function(d, market, weeks = 104) {
  if (is.null(market)) api_error(400, "Give a market, for example ?market=onion_azadpur")
  id <- check_market(d, market)
  weeks <- suppressWarnings(as.integer(one_value(weeks, "weeks")))
  if (is.na(weeks) || weeks < 1) api_error(400, "weeks must be a positive whole number")
  s <- d$recent[d$recent$series_id == id, ]
  s <- s[order(s$week), ]
  s <- utils::tail(s, weeks)
  data.frame(
    week = format(s$week),
    price_rs_kg = round(s$value / 100, 2),
    normal_rs_kg = round(s$norm_value / 100, 2),
    low_normal_rs_kg = round(s$lower / 100, 2),
    high_normal_rs_kg = round(s$upper / 100, 2),
    z = round(s$z, 2),
    signal = s$signal
  )
}

#' @rdname mp_api_handlers
#' @export
mp_api_leaders <- function(d, commodity = NULL) {
  s <- d$spillovers
  s <- s[s$leader %in% c(s$market_a, s$market_b), ]
  if (!is.null(commodity)) s <- s[tolower(s$commodity) == check_commodity(d, commodity), ]
  a_leads <- s$leader == s$market_a
  data.frame(
    commodity = s$commodity,
    leader = s$leader,
    follower = ifelse(a_leads, s$market_b, s$market_a),
    pass_through_pct = round(100 * ifelse(a_leads, s$pass_through_a_to_b, s$pass_through_b_to_a)),
    same_week_correlation = round(s$corr_same_week, 2),
    granger_q = signif(ifelse(a_leads, s$granger_q_a_to_b, s$granger_q_b_to_a), 2),
    weeks_of_data = s$n_weeks
  )
}

#' @rdname mp_api_handlers
#' @param state Optional state name (any case).
#' @param signal Optional signal: `alert`, `watch`, `normal` or `flagged`
#'   (watch or alert). `alert`, `watch` and `flagged` return only current
#'   readings (from the last two weeks), as the dashboard does.
#' @export
mp_api_india <- function(d, commodity = NULL, state = NULL, signal = NULL) {
  x <- d$india
  if (!is.null(commodity)) x <- x[tolower(x$commodity) == check_commodity(d, commodity), ]
  if (!is.null(state)) {
    state <- one_value(state, "state")
    if (!tolower(state) %in% tolower(d$india$state)) {
      api_error(404, paste0("No current data for state '", shorten(state), "'."))
    }
    x <- x[tolower(x$state) == tolower(state), ]
  }
  if (!is.null(signal)) {
    signal <- tolower(one_value(signal, "signal"))
    allowed <- c("alert", "watch", "normal", "flagged")
    if (!signal %in% allowed) {
      api_error(400, paste0("signal must be one of: ", paste(allowed, collapse = ", "), "."))
    }
    keep <- if (signal == "flagged") c("watch", "alert") else signal
    x <- x[x$signal %in% keep, ]
    # A watch or alert counts only while it is current, as on the dashboard
    # and in the bulletin (a reading from the last two weeks).
    if (signal != "normal") x <- x[x$weeks_since_data %in% 0:2, ]
  }
  data.frame(
    market = x$series_id,
    commodity = x$commodity,
    state = x$state,
    district = x$district,
    name = x$market,
    week = format(x$week),
    price_rs_kg = round(x$value / 100, 2),
    normal_rs_kg = round(x$norm_value / 100, 2),
    pct_vs_normal = round(100 * x$pct_vs_norm, 1),
    z = round(x$z, 2),
    signal = x$signal,
    direction = x$direction,
    confidence = x$confidence,
    status = x$status,
    weeks_since_data = x$weeks_since_data,
    norm_source = x$norm_source,
    data_quality = x$quality_grade,
    data_quality_score = x$quality_score,
    lat = x$lat,
    lon = x$lon
  )
}

#' @rdname mp_api_handlers
#' @export
mp_api_india_states <- function(d, commodity = NULL) {
  x <- d$india_states
  if (!is.null(commodity)) x <- x[tolower(x$commodity) == check_commodity(d, commodity), ]
  x$median_pct_vs_norm <- round(100 * x$median_pct_vs_norm, 1)
  names(x)[names(x) == "median_pct_vs_norm"] <- "median_pct_vs_normal"
  as.data.frame(x)
}

api_error <- function(status, message) {
  rlang::abort(message, class = "mp_api_error", status = status)
}

# A query parameter given more than once arrives as a vector; ask for one.
one_value <- function(x, name) {
  if (length(x) != 1) api_error(400, paste0("Give one value for ", name, "."))
  x
}

# Shorten user input before echoing it back in an error message.
shorten <- function(x, n = 40) {
  x <- as.character(x)
  if (nchar(x) > n) paste0(substr(x, 1, n), "...") else x
}

check_market <- function(d, market) {
  market <- one_value(market, "market")
  if (!market %in% d$panel$series_id) {
    api_error(404, paste0("Unknown market '", shorten(market), "'. See /markets for the list."))
  }
  market
}

check_commodity <- function(d, commodity) {
  commodity <- one_value(commodity, "commodity")
  c0 <- tolower(commodity)
  if (!c0 %in% tolower(d$panel$commodity)) {
    api_error(404, paste0("Unknown commodity '", shorten(commodity),
                          "'. Use one of: ", paste(unique(d$panel$commodity), collapse = ", ")))
  }
  c0
}
