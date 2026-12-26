# Net price at nearby mandis.

np_markets <- function() {
  tibble::tibble(
    series_id = c("a", "b", "c", "d", "e"),
    commodity = c("Onion", "Onion", "Onion", "Onion", "Tomato"),
    state = "Maharashtra", district = c("Nashik", "Nashik", "Pune", "Nagpur", "Nashik"),
    market = c("Lasalgaon", "Niphad", "Pune", "Nagpur", "Lasalgaon"),
    week = as.Date("2026-12-21"), value = c(2000, 2100, 2400, 3000, 900),
    weeks_since_data = c(0L, 1L, 0L, 0L, 0L),
    lat = c(20, 20, 18.5, 21.1, 20), lon = c(74, 74, 73.9, 79.1, 74)
  )
}

test_that("net price follows the formula and is sorted", {
  costs <- mp_net_costs(transport = 50, commission = 0.06, fees = 0.02, loss = 0.05)
  r <- mp_net_prices(np_markets(), "a", "Onion", costs = costs, max_km = 1000)
  expect_setequal(r$series_id, c("a", "b", "c", "d"))
  row <- r[r$series_id == "c", ]
  d <- mp_distance_km(20, 74, 18.5, 73.9)
  expect_equal(row$net, 2400 * 0.95 * 0.92 - 50 * d / 100, tolerance = 1e-9)
  expect_equal(row$transport + row$charges + row$lost, 2400 - row$net, tolerance = 1e-9)
  expect_equal(r$net, sort(r$net, decreasing = TRUE))
  expect_equal(r$net_vs_from[r$series_id == "a"], 0)
})

test_that("with no costs entered, net equals the price", {
  r <- mp_net_prices(np_markets(), "a", "Onion", max_km = 1000)
  expect_equal(r$net, r$price)
})

test_that("distance and price age limit the list", {
  r <- mp_net_prices(np_markets(), "a", "Onion", max_km = 300)
  expect_false("d" %in% r$series_id)               # Nagpur, about 550 km
  r0 <- mp_net_prices(np_markets(), "a", "Onion", max_km = 1000, max_weeks_old = 0)
  expect_false("b" %in% r0$series_id)              # price a week old
  r2 <- mp_net_prices(np_markets(), c(18.5, 73.9), "Onion", max_km = 50)
  expect_equal(r2$series_id, "c")
  expect_true(all(is.na(r2$net_vs_from)))
})

test_that("panel markets get their own location and forecast range", {
  panel <- tibble::tibble(series_id = "onion_lasalgaon", commodity = "Onion",
                          live_state = "Maharashtra", live_market = "Lasalgaon",
                          live_aliases = NA_character_, lat = 20.15, lon = 74.233)
  fc <- tibble::tibble(series_id = "onion_lasalgaon", h = 2L, forecast = 2050, lo = 1800, hi = 2300)
  costs <- mp_net_costs(commission = 0.1)
  r <- mp_net_prices(np_markets(), "c", "Onion", costs = costs, max_km = 1000,
                     forecasts = fc, panel = panel, h = 2)
  a <- r[r$series_id == "a", ]
  expect_equal(a$panel_series, "onion_lasalgaon")
  expect_equal(a$km, round(mp_distance_km(18.5, 73.9, 20.15, 74.233)))
  expect_equal(c(a$net_lo, a$net_hi), c(1800, 2300) * 0.9)
  expect_true(all(is.na(r$net_lo[r$series_id != "a"])))
  expect_equal(mp_panel_markets(panel, np_markets())$india_series, "a")
})

test_that("bad inputs fail with a clear message", {
  expect_error(mp_net_costs(commission = 6), "shares")
  expect_error(mp_net_costs(transport = -1), "zero or more")
  expect_error(mp_net_prices(np_markets(), "e", "Onion"), "not a Onion market")
  m <- np_markets(); m$lat[1] <- NA
  expect_error(mp_net_prices(m, "a", "Onion"), "no location")
  expect_error(mp_net_prices(m[, -1], "a", "Onion"), "lacks: series_id")
})
