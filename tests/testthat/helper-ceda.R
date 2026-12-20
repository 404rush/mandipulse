# A fake CEDA server. It answers like the real API: results wrapped in
# {"output": {"type": ..., "data": [...]}}, IDs instead of names.
fake_geographies <- data.frame(
  census_state_id = c(27, 27, 29, 7, 7),
  census_state_name = c("Maharashtra", "Maharashtra", "Karnataka", "NCT of Delhi", "NCT of Delhi"),
  census_district_id = c(516, 521, 572, 90, 91),
  census_district_name = c("Nashik", "Pune", "Kolar", "North West", "South")
)

fake_markets <- list(
  "23 27 516" = data.frame(market_id = c(101, 102), market_name = c("Lasalgaon", "Pimpalgaon")),
  "78 27 521" = data.frame(market_id = 201, market_name = "Pune"),
  "78 29 572" = data.frame(market_id = 301, market_name = "Kolar"),
  "23 7 90" = data.frame(market_id = 401, market_name = "Azadpur")
)

ceda_ok <- function(data) {
  httr2::response_json(body = list(output = list(type = "success", data = data)))
}

ceda_none <- function() {
  httr2::response_json(body = list(output = list(type = "error",
                                                 message = "No data exists", data = list())))
}

fake_ceda <- function(log = NULL) {
  function(req) {
    path <- sub(".*/v1/", "", req$url)
    body <- req$body$data
    if (!is.null(log)) log$calls <- c(log$calls, list(list(path = path, body = body)))
    if (path == "agmarknet/geographies") return(ceda_ok(fake_geographies))
    if (path == "agmarknet/markets") {
      m <- fake_markets[[paste(body$commodity_id, body$state_id, body$district_id)]]
      return(if (is.null(m)) ceda_none() else ceda_ok(m))
    }
    if (path == "agmarknet/prices") {
      return(ceda_ok(data.frame(
        date = c("2020-01-06T00:00:00.000Z", "2020-01-06T00:00:00.000Z", "2020-01-07T00:00:00.000Z"),
        commodity_id = body$commodity_id, census_state_id = body$state_id,
        census_district_id = body$district_id[[1]],
        market_id = c(101, 102, 101),
        min_price = c(800, 900, 850), max_price = c(1200, 1300, 1250),
        modal_price = c(1000, 1100, 1050)
      )))
    }
    if (path == "agmarknet/quantities") {
      return(ceda_ok(data.frame(
        date = c("2020-01-06T00:00:00.000Z", "2020-01-07T00:00:00.000Z"),
        market_id = c(101, 101), quantity = c(2500, 2700)
      )))
    }
    httr2::response(404)
  }
}

small_panel <- function() {
  tibble::tibble(
    series_id = c("onion_lasalgaon", "onion_pimpalgaon", "tomato_kolar", "onion_azadpur"),
    commodity = c("Onion", "Onion", "Tomato", "Onion"),
    ceda_commodity_id = c(23L, 23L, 78L, 23L),
    role = c("producer", "producer", "producer", "consumer"),
    census_state = c("Maharashtra", "Maharashtra", "Karnataka", "NCT of Delhi"),
    census_district = c("Nashik", "Nashik", "Kolar", NA),
    ceda_market = c("Lasalgaon", "Pimpalgaon", "Kolar", "Azadpur"),
    live_state = c("Maharashtra", "Maharashtra", "Karnataka", "NCT of Delhi"),
    live_market = c("Lasalgaon", "Pimpalgaon", "Kolar", "Azadpur")
  )
}
