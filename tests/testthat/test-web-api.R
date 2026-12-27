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

# A copy of the fixture data that a test can damage.
fixture_copy <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  file.copy(fixture_source(), dir, recursive = TRUE)
  file.path(dir, "data")
}

test_that("the column list matches the tables the pipeline writes", {
  for (name in names(.dash_tables)) {
    header <- names(utils::read.csv(file.path(fixture_source(), "analysis", paste0(name, ".csv")),
                                    nrows = 1))
    expect_equal(.dash_tables[[name]], header, info = name)
  }
})

test_that("a table that fails to load comes back empty with its usual columns", {
  src <- fixture_copy()
  unlink(file.path(src, "analysis", "forecasts.csv"))
  writeLines(c("not,a", "\"broken"), file.path(src, "analysis", "spillovers.csv"))
  d <- mp_load_dashboard(src, ttl = 0)
  expect_setequal(d$missing, c("forecasts", "spillovers"))
  expect_equal(nrow(d$forecasts), 0)
  expect_equal(names(d$forecasts), .dash_tables$forecasts)
  # handlers and the forecast card cope with the empty table
  expect_equal(nrow(mp_api_forecast(d, "onion_azadpur")), 0)
  expect_equal(nrow(mp_api_leaders(d)), 0)
  expect_equal(mp_api_health(d)$tables_missing, I(c("forecasts", "spillovers")))
})

test_that("a partial load never replaces a complete one, and is retried soon", {
  src <- fixture_copy()
  good <- mp_load_dashboard(src, ttl = 0)
  expect_length(good$missing, 0)

  # the forecasts file disappears (for example a failed download)
  file.rename(file.path(src, "analysis", "forecasts.csv"), file.path(src, "f.csv"))
  kept <- mp_load_dashboard(src, ttl = 0)
  expect_length(kept$missing, 0)
  expect_equal(nrow(kept$forecasts), nrow(good$forecasts))

  # with no complete copy cached, the partial load is served but kept only
  # for `retry` seconds, not the full ttl
  rm(list = src, envir = .dash_cache)
  partial <- mp_load_dashboard(src, ttl = 0)
  expect_equal(partial$missing, "forecasts")
  partial$loaded_at <- Sys.time() - 120
  assign(src, partial, envir = .dash_cache)
  file.rename(file.path(src, "f.csv"), file.path(src, "analysis", "forecasts.csv"))
  fixed <- mp_load_dashboard(src, ttl = 3600, retry = 60)
  expect_length(fixed$missing, 0)
  expect_gt(nrow(fixed$forecasts), 0)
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
  expect_true("why" %in% names(f))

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
  expect_match(a$meaning, "not a confirmed shortage", fixed = TRUE)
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

test_that("a parameter given twice is a 400, and long input is not echoed in full", {
  d <- mp_load_dashboard(fixture_source(), ttl = 0)
  twice <- list(
    function() mp_api_forecast(d, c("onion_azadpur", "tomato_azadpur")),
    function() mp_api_series(d, c("onion_azadpur", "x")),
    function() mp_api_series(d, "onion_azadpur", weeks = c(5, 6)),
    function() mp_api_latest(d, c("onion", "tomato")),
    function() mp_api_leaders(d, c("onion", "tomato"))
  )
  for (f in twice) {
    e <- tryCatch(f(), mp_api_error = function(e) e)
    expect_equal(e$status, 400)
    expect_match(conditionMessage(e), "Give one value")
  }
  e <- tryCatch(mp_api_forecast(d, strrep("A", 5000)), mp_api_error = function(e) e)
  expect_equal(e$status, 404)
  expect_lt(nchar(conditionMessage(e)), 120)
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
  expect_equal(httr2::resp_header(missing, "X-Content-Type-Options"), "nosniff")

  twice <- get("forecast?market=onion_azadpur&market=tomato_azadpur")
  expect_equal(httr2::resp_status(twice), 400)
})

test_that("the all-India endpoints filter by commodity, state and signal", {
  d <- mp_load_dashboard(fixture_source(), ttl = 0)
  all <- mp_api_india(d)
  expect_equal(nrow(all), nrow(d$india))
  on <- mp_api_india(d, "onion")
  expect_true(all(on$commodity == "Onion"))
  flagged <- mp_api_india(d, state = "karnataka", signal = "flagged")
  expect_setequal(flagged$name, c("Kolar APMC", "Mulbagal APMC"))
  expect_equal(flagged$price_rs_kg[flagged$name == "Kolar APMC"], 9.3)
  expect_equal(nrow(mp_api_india(d, "tomato", signal = "watch")), 0)
  expect_true("weeks_since_data" %in% names(all))
  expect_true(all(c("norm_source", "data_quality", "data_quality_score", "lat", "lon") %in% names(all)))
  expect_true(all(all$data_quality %in% c("A", "B", "C", NA)))
  # A watch or alert from more than two weeks ago is not current.
  d2 <- d
  d2$india$weeks_since_data[d2$india$signal %in% c("watch", "alert")] <- 3L
  expect_equal(nrow(mp_api_india(d2, signal = "flagged")), 0)
  expect_equal(nrow(mp_api_india(d2, signal = "alert")), 0)
  expect_equal(nrow(mp_api_india(d2)), nrow(d$india))   # no filter: everything listed

  e <- tryCatch(mp_api_india(d, state = "Atlantis"), mp_api_error = function(e) e)
  expect_equal(e$status, 404)
  e <- tryCatch(mp_api_india(d, signal = "panic"), mp_api_error = function(e) e)
  expect_equal(e$status, 400)
  e <- tryCatch(mp_api_india(d, state = c("Kerala", "Goa")), mp_api_error = function(e) e)
  expect_equal(e$status, 400)

  st <- mp_api_india_states(d, "onion")
  expect_equal(st$state, c("Maharashtra", "Karnataka"))
  expect_equal(st$median_pct_vs_normal[1], 22.5)
})

test_that("a data folder from before version 1.1.0 is not a failed load", {
  dir <- withr::local_tempdir()
  file.copy(fixture_source(), dir, recursive = TRUE)
  src <- file.path(dir, "data")
  for (f in c("india_latest", "india_states", "event_thresholds", "event_leave_one_out",
              "arrival_check")) {
    unlink(file.path(src, "analysis", paste0(f, ".csv")))
  }
  d <- mp_load_dashboard(src, ttl = 0)
  expect_length(d$missing, 0)
  expect_equal(nrow(d$india), 0)
  expect_equal(nrow(mp_api_india(d)), 0)
})

test_that("the record and calibration endpoints return the logged forecasts and ranges", {
  d <- mp_load_dashboard(test_path("fixtures", "data"), ttl = 0)
  r <- mp_api_record(d)
  expect_true(all(c("published", "actual_rs_kg", "in_range", "status") %in% names(r)))
  expect_true(any(r$status == "scored"))
  expect_true(all(mp_api_record(d, "onion_azadpur")$market == "onion_azadpur"))
  expect_error(mp_api_record(d, "nowhere"), class = "mp_api_error")
  cal <- mp_api_calibration(d, "tomato")
  expect_true(all(cal$commodity == "Tomato"))
  expect_setequal(unique(cal$weeks), c("All", "Ordinary", "Crisis"))
  expect_true(all(mp_api_calibration(d, "all")$commodity == "All"))
  expect_error(mp_api_calibration(d, "mango"), class = "mp_api_error")
})
