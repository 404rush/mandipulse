fixture_source <- function() test_path("fixtures", "data")

test_that("analysis tables load from a folder and are cached", {
  d <- mp_load_dashboard(fixture_source(), ttl = 0)
  expect_equal(nrow(d$panel), 13)
  expect_s3_class(d$latest$week, "Date")
  expect_s3_class(d$forecasts$target_week, "Date")
  expect_equal(d$as_of, max(d$latest$week))

  again <- mp_load_dashboard(fixture_source(), ttl = 3600)
  expect_identical(again$loaded_at, d$loaded_at) # served from cache
  fresh <- mp_load_dashboard(fixture_source(), ttl = 0)
  expect_false(identical(fresh$loaded_at, d$loaded_at))
})

test_that("a missing data folder gives a clear error", {
  expect_error(mp_load_dashboard(withr::local_tempdir(), ttl = 0), "No analysis tables found")
})

test_that("the data source defaults to the repository and can be overridden", {
  withr::local_envvar(MANDIPULSE_DATA = "")
  expect_match(mp_data_source(), "^https://raw.githubusercontent.com/404rush/mandipulse/")
  withr::local_envvar(MANDIPULSE_DATA = "data")
  expect_equal(mp_data_source(), "data")
})

test_that("handlers return the documented fields", {
  d <- mp_load_dashboard(fixture_source(), ttl = 0)
  h <- mp_api_health(d)
  expect_equal(h$status, "ok")
  expect_equal(h$latest_week, format(d$as_of))

  m <- mp_api_markets(d)
  expect_equal(nrow(m), 13)
  expect_true(all(c("market", "lat", "lon", "signal") %in% names(m)))

  l <- mp_api_latest(d, "TOMATO")
  expect_true(all(l$commodity == "Tomato"))
  expect_equal(l$price_rs_kg, round(d$latest$value[d$latest$commodity == "Tomato"] / 100, 2))

  f <- mp_api_forecast(d, "onion_azadpur")
  expect_equal(f$weeks_ahead, 1:4)
  expect_true(all(f$low_rs_kg <= f$forecast_rs_kg & f$forecast_rs_kg <= f$high_rs_kg))

  s <- mp_api_series(d, "tomato_kolar", weeks = 5)
  expect_equal(nrow(s), 5)
  expect_true(all(diff(as.Date(s$week)) == 7))

  ld <- mp_api_leaders(d, "onion")
  expect_true(all(ld$commodity == "Onion"))
  expect_true("onion_lasalgaon" %in% ld$leader)
  expect_false(any(ld$leader %in% c("two-way", "none")))
})

test_that("alerts list current signals and likely followers", {
  d <- mp_load_dashboard(fixture_source(), ttl = 0)
  d$latest$signal[d$latest$series_id == "onion_lasalgaon"] <- "alert"
  d$latest$weeks_since_data[d$latest$series_id == "onion_lasalgaon"] <- 0L
  d$ripple <- tibble::tibble(
    commodity = "Onion", source = "onion_lasalgaon", source_signal = "alert",
    source_direction = "spike", source_pct_vs_norm = 0.8, follower = "onion_azadpur",
    lag_weeks = 0L, pass_through = 0.71, follower_pct_vs_norm = 0.1
  )
  a <- mp_api_alerts(d)
  expect_true("onion_lasalgaon" %in% a$alerts$market)
  expect_equal(a$likely_to_follow$pass_through_pct, 71)
})

test_that("bad requests raise errors with HTTP statuses", {
  d <- mp_load_dashboard(fixture_source(), ttl = 0)
  e <- tryCatch(mp_api_forecast(d, "onion_mars"), mp_api_error = function(e) e)
  expect_equal(e$status, 404)
  expect_match(conditionMessage(e), "Unknown market 'onion_mars'")
  e <- tryCatch(mp_api_latest(d, "garlic"), mp_api_error = function(e) e)
  expect_equal(e$status, 404)
  e <- tryCatch(mp_api_series(d, NULL), mp_api_error = function(e) e)
  expect_equal(e$status, 400)
  e <- tryCatch(mp_api_series(d, "tomato_kolar", weeks = "lots"), mp_api_error = function(e) e)
  expect_equal(e$status, 400)
})

test_that("the API answers over HTTP", {
  skip_on_cran()
  skip_if_not_installed("plumber")
  skip_if_not_installed("callr")
  port <- httpuv::randomPort()
  src <- normalizePath(fixture_source())
  srv <- callr::r_bg(function(src, port) {
    plumber::pr_run(mandipulse::mp_api(src, ttl = 0), port = port, docs = FALSE, quiet = TRUE)
  }, args = list(src = src, port = port))
  on.exit(srv$kill(), add = TRUE)

  base <- paste0("http://127.0.0.1:", port)
  get <- function(path) {
    httr2::request(base) |> httr2::req_url_path_append(path) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_retry(max_tries = 20, is_transient = function(resp) FALSE,
                       backoff = function(i) 0.5) |>
      httr2::req_perform()
  }
  health <- NULL
  for (i in 1:40) {
    health <- tryCatch(get("health"), error = function(e) NULL)
    if (!is.null(health)) break
    Sys.sleep(0.5)
  }
  expect_false(is.null(health))
  expect_equal(httr2::resp_body_json(health)$status, "ok")

  fc <- httr2::resp_body_json(get("forecast?market=tomato_azadpur"), simplifyVector = TRUE)
  expect_equal(fc$weeks_ahead, 1:4)

  missing <- get("forecast?market=onion_mars")
  expect_equal(httr2::resp_status(missing), 404)
  expect_match(httr2::resp_body_json(missing)$error[[1]], "Unknown market")
})
