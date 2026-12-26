#' Net price at nearby mandis
#'
#' What a seller would keep per quintal at each mandi within reach: the
#' latest modal price, less the costs the seller enters. MandiPulse has no
#' data on transport, commission, fees or losses, so every cost starts at
#' zero and nothing is assumed.
#'
#' For each mandi:
#'
#' `net = price x (1 - loss) x (1 - commission - fees) - transport x km / 100`
#'
#' where `transport` is in rupees per quintal per 100 km and the shares are
#' fractions (0.06 for 6%). Distances are straight lines between district
#' points ([mp_locate_markets()]), so real road distances are longer; panel
#' markets use their own coordinates. For panel markets the forecast range
#' `h` weeks ahead is shown too, gross and net of the same costs.
#'
#' Modal prices mix varieties and grades, and a market a long way off may
#' price a different quality, so a gap between two mandis is not a margin.
#'
#' @param markets All-India latest prices with locations:
#'   [mp_india_latest()] passed through [mp_locate_markets()].
#' @param from Where the seller starts: a `series_id` in `markets`, or
#'   `c(lat, lon)`.
#' @param commodity Crop.
#' @param costs Output of `mp_net_costs()`.
#' @param max_km Furthest market to list.
#' @param max_weeks_old Oldest price to use, in weeks.
#' @param forecasts,panel Optional: [mp_forecast_latest()] and
#'   [mp_load_panel()], to add the forecast range for panel markets.
#' @param h Forecast horizon in weeks.
#' @return One row per market, highest net first: `series_id`, `market`,
#'   `district`, `state`, `km`, `week`, `weeks_old`, `price`, `transport`,
#'   `charges` (commission and fees), `lost` (weight loss), `net`,
#'   `net_vs_from` (against the starting market, if `from` is one),
#'   `forecast_lo`, `forecast_hi`, `net_lo`, `net_hi` and `panel_series`.
#' @export
mp_net_prices <- function(markets, from, commodity, costs = mp_net_costs(), max_km = 300,
                          max_weeks_old = 1, forecasts = NULL, panel = NULL, h = 2) {
  need <- c("series_id", "commodity", "state", "district", "market", "week", "value",
            "weeks_since_data", "lat", "lon")
  miss <- setdiff(need, names(markets))
  if (length(miss)) stop("`markets` lacks: ", paste(miss, collapse = ", "), call. = FALSE)
  m <- markets[markets$commodity %in% commodity, ]
  m$panel_series <- NA_character_
  if (!is.null(panel)) {
    pm <- mp_panel_markets(panel, m)
    hit <- match(m$series_id, pm$india_series)
    m$panel_series <- pm$series_id[hit]
    has <- !is.na(hit)
    m$lat[has] <- panel$lat[match(m$panel_series[has], panel$series_id)]
    m$lon[has] <- panel$lon[match(m$panel_series[has], panel$series_id)]
  }
  if (is.character(from)) {
    start <- m[m$series_id == from, ]
    if (nrow(start) != 1) stop("`from` is not a ", commodity, " market in `markets`.", call. = FALSE)
    if (is.na(start$lat)) stop("The starting market has no location.", call. = FALSE)
    origin <- c(start$lat, start$lon)
  } else {
    if (length(from) != 2 || any(!is.finite(from))) stop("`from` needs a series_id or c(lat, lon).", call. = FALSE)
    origin <- from
  }
  m$km <- mp_distance_km(origin[1], origin[2], m$lat, m$lon)
  m <- m[!is.na(m$km) & m$km <= max_km & !is.na(m$value) &
           m$weeks_since_data %in% seq.int(0L, as.integer(max_weeks_old)), ]
  net <- function(price) {
    kept <- price * (1 - costs$loss)
    kept * (1 - costs$commission - costs$fees) - costs$transport * m$km / 100
  }
  out <- tibble::tibble(
    series_id = m$series_id, market = m$market, district = m$district, state = m$state,
    km = round(m$km), week = m$week, weeks_old = m$weeks_since_data, price = m$value,
    transport = costs$transport * m$km / 100,
    charges = m$value * (1 - costs$loss) * (costs$commission + costs$fees),
    lost = m$value * costs$loss,
    net = net(m$value),
    net_vs_from = NA_real_,
    forecast_lo = NA_real_, forecast_hi = NA_real_, net_lo = NA_real_, net_hi = NA_real_,
    panel_series = m$panel_series
  )
  if (is.character(from)) {
    base <- out$net[out$series_id == from]
    if (length(base) == 1) out$net_vs_from <- out$net - base
  }
  if (!is.null(forecasts) && any(!is.na(out$panel_series))) {
    f <- forecasts[forecasts$h == h, ]
    k <- match(out$panel_series, f$series_id)
    out$forecast_lo <- f$lo[k]
    out$forecast_hi <- f$hi[k]
    out$net_lo <- net(out$forecast_lo)
    out$net_hi <- net(out$forecast_hi)
  }
  out[order(-out$net, out$km), ]
}

#' @rdname mp_net_prices
#' @param transport Rupees per quintal per 100 km.
#' @param commission,fees Shares of the sale value (0.06 for 6%).
#' @param loss Share of weight lost on the way (0.02 for 2%).
#' @export
mp_net_costs <- function(transport = 0, commission = 0, fees = 0, loss = 0) {
  vals <- c(transport = transport, commission = commission, fees = fees, loss = loss)
  if (any(!is.finite(vals)) || any(vals < 0)) stop("Costs must be zero or more.", call. = FALSE)
  if (commission + fees >= 1 || loss >= 1) {
    stop("Commission, fees and loss are shares: 0.06 means 6%.", call. = FALSE)
  }
  as.list(vals)
}

#' Which all-India market is each panel market?
#'
#' Matches each panel series to the all-India market with the same crop,
#' state and live name (or one of its `live_aliases`).
#'
#' @param panel Output of [mp_load_panel()].
#' @param markets All-India markets with `series_id`, `commodity`, `state`
#'   and `market`.
#' @return `series_id` (panel) and `india_series`, for panel series found.
#' @export
mp_panel_markets <- function(panel, markets) {
  keys <- panel_live_keys(panel)
  mk <- paste(norm_key(markets$commodity), norm_key(markets$state), market_key(markets$market))
  hit <- match(keys$key, mk)
  out <- tibble::tibble(series_id = keys$series_id, india_series = markets$series_id[hit])
  out <- out[!is.na(out$india_series), ]
  out[!duplicated(out$series_id), ]
}
