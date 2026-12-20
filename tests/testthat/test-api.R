test_that("a missing API key gives a clear error", {
  withr::local_envvar(DATA_GOV_IN_API_KEY = "")
  expect_error(mp_api_key(), "DATA_GOV_IN_API_KEY is not set")
})

test_that("the request carries key, format, paging and filters", {
  req <- mp_request(
    filters = list(commodity = "Tomato", "state.keyword" = "NCT of Delhi"),
    offset = 2000, limit = 1000, key = "test-key", resource = "abc-123"
  )
  url <- utils::URLdecode(req$url)
  expect_match(url, "api.data.gov.in/resource/abc-123", fixed = TRUE)
  expect_match(url, "api-key=test-key", fixed = TRUE)
  expect_match(url, "format=json", fixed = TRUE)
  expect_match(url, "offset=2000", fixed = TRUE)
  expect_match(url, "limit=1000", fixed = TRUE)
  expect_match(url, "filters[commodity]=Tomato", fixed = TRUE)
  expect_match(url, "filters[state.keyword]=NCT of Delhi", fixed = TRUE)
})

test_that("unnamed filters are rejected", {
  expect_error(mp_request(filters = list("Tomato"), key = "k"), "must be named")
})

test_that("the resource ID can be overridden from the environment", {
  withr::local_envvar(MANDIPULSE_RESOURCE_ID = "my-resource")
  req <- mp_request(key = "k")
  expect_match(req$url, "/resource/my-resource?", fixed = TRUE)
})

test_that("mp_fetch_all pages until the server total is reached", {
  # Fake server: 5 records in total, served 2 at a time.
  all_records <- data.frame(
    state = "S", district = "D", market = paste0("M", 1:5),
    commodity = "Onion", variety = "Red", grade = "FAQ",
    arrival_date = "19/12/2026", min_price = "1", max_price = "3",
    modal_price = "2"
  )
  calls <- 0
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1
    q <- httr2::url_parse(req$url)$query
    offset <- as.integer(q$offset)
    limit <- as.integer(q$limit)
    rows <- seq(offset + 1, min(offset + limit, nrow(all_records)))
    body <- list(total = nrow(all_records), records = all_records[rows, ])
    httr2::response_json(body = body)
  })

  out <- mp_fetch_all(limit = 2, key = "k")
  expect_equal(nrow(out), 5)
  expect_equal(out$market, paste0("M", 1:5))
  expect_equal(calls, 3)
})

test_that("mp_fetch_watchlist makes one filtered query per commodity", {
  seen <- character()
  httr2::local_mocked_responses(function(req) {
    q <- httr2::url_parse(req$url)$query
    seen <<- c(seen, q[["filters[commodity]"]])
    httr2::response_json(body = list(total = 0, records = list()))
  })
  mp_fetch_watchlist(key = "k")
  expect_equal(seen, c("Tomato", "Onion", "Potato"))
})
