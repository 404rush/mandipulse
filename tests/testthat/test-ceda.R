test_that("a missing CEDA key gives a clear error", {
  withr::local_envvar(CEDA_API_KEY = "")
  expect_error(mp_ceda_key(), "CEDA_API_KEY is not set")
})

test_that("requests use bearer auth and send district IDs as an array", {
  req <- mp_ceda_request(
    "agmarknet/prices",
    list(commodity_id = 78, district_id = as.list(522L)),
    key = "secret", pause = 0
  )
  expect_equal(req$url, "https://api.ceda.ashoka.edu.in/v1/agmarknet/prices")
  # httr2 >= 1.1 stores the Authorization header as a secret, readable only
  # through req_get_headers(); older versions keep it as plain text.
  auth <- if (exists("req_get_headers", asNamespace("httr2"))) {
    httr2::req_get_headers(req, "reveal")$Authorization
  } else {
    req$headers$Authorization
  }
  expect_equal(auth, "Bearer secret")
  json <- jsonlite::toJSON(req$body$data, auto_unbox = TRUE)
  expect_match(json, '"district_id":[522]', fixed = TRUE)
})

test_that("successful responses are unwrapped and 'no data' becomes empty", {
  httr2::local_mocked_responses(fake_ceda())
  geo <- mp_ceda_geographies(key = "k", pause = 0)
  expect_equal(nrow(geo), 5)

  none <- mp_ceda_markets(23, 27, 999, key = "k", pause = 0)
  expect_equal(nrow(none), 0)
  expect_equal(attr(none, "ceda_message"), "No data exists")
})

test_that("series requests carry the full date range and district list", {
  log <- new.env()
  httr2::local_mocked_responses(fake_ceda(log))
  mp_ceda_series("quantities", 23, 27, 516, from = "2001-01-01",
                 to = as.Date("2026-12-20"), key = "k", pause = 0)
  body <- log$calls[[1]]$body
  expect_equal(log$calls[[1]]$path, "agmarknet/quantities")
  expect_equal(body$from_date, "2001-01-01")
  expect_equal(body$to_date, "2026-12-20")
  expect_equal(body$district_id, list(516L))
})

test_that("price and arrival rows are tidied with calendar dates", {
  httr2::local_mocked_responses(fake_ceda())
  p <- mp_ceda_parse_prices(mp_ceda_series("prices", 23, 27, 516, key = "k", pause = 0))
  expect_equal(p$date[1], as.Date("2020-01-06"))
  expect_type(p$modal_price, "double")
  q <- mp_ceda_parse_quantities(mp_ceda_series("quantities", 23, 27, 516, key = "k", pause = 0))
  expect_equal(q$arrivals_tonnes, c(2500, 2700))
})

test_that("an unknown quantity column is reported, not guessed", {
  rows <- tibble::tibble(date = "2020-01-01", market_id = 1, tonnage_unknown = 5)
  expect_error(mp_ceda_parse_quantities(rows), "Cannot find the quantity column")
})

test_that("panel names resolve to CEDA IDs, searching the state when district is blank", {
  httr2::local_mocked_responses(fake_ceda())
  resolved <- mp_resolve_panel(
    small_panel(),
    geographies = mp_ceda_geographies(key = "k", pause = 0),
    markets_fn = function(c, s, d) mp_ceda_markets(c, s, d, key = "k", pause = 0)
  )
  expect_equal(resolved$market_id, c(101L, 102L, 301L, 401L))
  expect_equal(resolved$ceda_district_name[4], "North West")
  expect_true(is.na(resolved$census_district[4])) # original column untouched
  expect_equal(resolved$census_state_id[3], 29L)
})

test_that("unresolvable rows are all reported together with suggestions", {
  httr2::local_mocked_responses(fake_ceda())
  bad <- small_panel()
  bad$census_district[1] <- "Nasik"
  bad$ceda_market[3] <- "Kolarr"
  err <- expect_error(mp_resolve_panel(
    bad,
    geographies = mp_ceda_geographies(key = "k", pause = 0),
    markets_fn = function(c, s, d) mp_ceda_markets(c, s, d, key = "k", pause = 0)
  ))
  expect_match(conditionMessage(err), "Could not resolve 2 panel row")
  expect_match(conditionMessage(err), "district 'Nasik' not found.*Closest: Nashik")
  expect_match(conditionMessage(err), "market 'Kolarr'.*no match")
})

test_that("backfill saves one file per district and indicator, then resumes", {
  skip_if_not_installed("nanoparquet")
  log <- new.env()
  httr2::local_mocked_responses(fake_ceda(log))
  panel <- small_panel()[1:2, ]
  panel$census_state_id <- 27L
  panel$census_district_id <- 516L
  panel$market_id <- c(101L, 102L)
  dir <- withr::local_tempdir()

  paths <- suppressMessages(mp_ceda_backfill(panel, dir = dir, key = "k", pause = 0))
  expect_equal(basename(paths), c("c23_s27_d516.parquet", "c23_s27_d516.parquet"))
  expect_length(log$calls, 2)

  prices <- mp_read_history(dir, "prices")
  expect_setequal(prices$series_id, c("onion_lasalgaon", "onion_pimpalgaon"))

  suppressMessages(mp_ceda_backfill(panel, dir = dir, key = "k", pause = 0))
  expect_length(log$calls, 2) # nothing downloaded again
})

test_that("backfill refuses an unresolved panel", {
  expect_error(mp_ceda_backfill(small_panel(), key = "k"), "Panel is not resolved")
})
