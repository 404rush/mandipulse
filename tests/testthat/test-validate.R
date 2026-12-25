test_that("the fixture passes error checks and records the known quirks", {
  checks <- mp_validate_prices(fixture_prices(), today = as.Date("2026-12-20"))
  expect_true(all(checks$ok[checks$severity == "error"]))
  expect_equal(checks$n_fail[checks$check == "price_order"], 1)
  expect_equal(checks$n_fail[checks$check == "modal_price_known"], 1)
  expect_message(mp_assert_valid(checks), "price_order \\(1\\)")
})

test_that("future dates are counted and dropped, not fatal", {
  p <- fixture_prices()
  p$arrival_date[1] <- as.Date("2027-01-15")
  checks <- mp_validate_prices(p, today = as.Date("2026-12-20"))
  expect_message(mp_assert_valid(checks), "no_future_dates \\(1\\)")
  expect_equal(nrow(mp_drop_invalid(p, today = as.Date("2026-12-20"))), nrow(p) - 1)
})

test_that("duplicate keys stop the pipeline", {
  p <- fixture_prices()
  p <- rbind(p, p[1, ])
  expect_error(mp_assert_valid(mp_validate_prices(p)), "unique_keys")
})

test_that("check results append to one log across runs", {
  path <- file.path(withr::local_tempdir(), "checks", "log.csv")
  checks <- mp_validate_prices(fixture_prices(), today = as.Date("2026-12-20"))
  mp_log_checks(checks, path, run_at = as.POSIXct("2026-12-19 13:41:00", tz = "UTC"))
  mp_log_checks(checks, path, run_at = as.POSIXct("2026-12-20 13:41:00", tz = "UTC"))
  log <- utils::read.csv(path)
  expect_equal(nrow(log), 2 * nrow(checks))
  expect_equal(unique(log$run_at), c("2026-12-19 13:41:00", "2026-12-20 13:41:00"))
})

test_that("an empty table stops the pipeline", {
  p <- fixture_prices()[0, ]
  expect_error(mp_assert_valid(mp_validate_prices(p)), "has_rows")
})

test_that("a record with a missing key is counted and dropped, not fatal", {
  p <- fixture_prices()
  p$market[1] <- NA
  checks <- mp_validate_prices(p, today = as.Date("2026-12-20"))
  expect_equal(checks$severity[checks$check == "no_missing_keys"], "warn")
  expect_equal(checks$n_fail[checks$check == "no_missing_keys"], 1)
  expect_message(mp_assert_valid(checks), "no_missing_keys \\(1\\)")
  kept <- mp_drop_invalid(p)
  expect_equal(nrow(kept), nrow(p) - 1)
  expect_false(anyNA(kept$market))
})
