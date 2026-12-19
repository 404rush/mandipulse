test_that("responses parse to all-character snake_case tibbles", {
  raw <- mp_parse_response(fixture_body())
  expect_s3_class(raw, "tbl_df")
  expect_equal(nrow(raw), 6)
  expect_true(all(vapply(raw, is.character, logical(1))))
  expect_true(is.na(raw$modal_price[6]))
})

test_that("an empty response gives an empty tibble", {
  expect_equal(nrow(mp_parse_response(list(records = list()))), 0)
})

test_that("field names are normalised whatever the casing", {
  expect_equal(
    mp_clean_names(c("State", "Arrival_Date", "Modal Price", "min-price")),
    c("state", "arrival_date", "modal_price", "min_price")
  )
})

test_that("cleaning parses dates and prices and drops duplicates", {
  p <- fixture_prices()
  expect_s3_class(p$arrival_date, "Date")
  expect_type(p$modal_price, "double")
  expect_equal(nrow(p), 5) # the repeated Azadpur row is gone
  onion <- p[p$market == "Lasalgaon", ]
  expect_equal(onion$modal_price, 2400) # "2,400" parsed
  expect_true("Agra" %in% p$market) # whitespace squashed
})

test_that("rows with min > max are flagged, not dropped", {
  p <- fixture_prices()
  kolar <- p[p$market == "Kolar", ]
  expect_false(kolar$price_order_ok)
})

test_that("ISO dates are accepted too", {
  raw <- mp_parse_response(fixture_body())
  raw$arrival_date <- "2026-12-19"
  expect_equal(unique(mp_clean_prices(raw)$arrival_date), as.Date("2026-12-19"))
})

test_that("a missing column stops cleaning", {
  raw <- mp_parse_response(fixture_body())
  raw$modal_price <- NULL
  expect_error(mp_clean_prices(raw), "Missing column\\(s\\): modal_price")
})

test_that("watchlist filtering ignores case", {
  p <- fixture_prices()
  p$commodity[p$commodity == "Onion"] <- "ONION"
  kept <- mp_keep_commodities(p)
  expect_false("Banana" %in% kept$commodity)
  expect_true("ONION" %in% kept$commodity)
})
