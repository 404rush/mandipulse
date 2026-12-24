fc_week <- function(origin, value = 2000) {
  tibble::tibble(series_id = c("onion_a", "onion_a", "tomato_b"), origin = as.Date(origin),
                 h = c(1L, 2L, 1L), target_week = as.Date(origin) + 7 * c(1, 2, 1),
                 model = "blend", forecast = value, lo = value * 0.9, hi = value * 1.1,
                 leader = NA, note = NA)
}
latest_week <- function(week, signal = c("alert", "normal")) {
  tibble::tibble(series_id = c("onion_a", "tomato_b"), week = as.Date(week),
                 signal = signal, direction = ifelse(signal == "normal", NA, "spike"),
                 value = c(3000, 1000), norm_value = c(2000, 1000), pct_vs_norm = c(0.5, 0),
                 z = c(2.6, 0.1), confidence = "high", weeks_since_data = 0L)
}

test_that("the log only grows, and never rewrites what is there", {
  dir <- withr::local_tempdir()
  n1 <- mp_log_week(fc_week("2026-12-07"), latest_week("2026-12-07"), dir, as.Date("2026-12-08"))
  expect_equal(unname(n1), c(3L, 1L))
  first <- readLines(file.path(dir, "forecasts.csv"))

  # Same week again (a rerun), even with different numbers: nothing changes.
  n2 <- mp_log_week(fc_week("2026-12-07", 9999), latest_week("2026-12-07"), dir, as.Date("2026-12-09"))
  expect_equal(unname(n2), c(0L, 0L))
  expect_equal(readLines(file.path(dir, "forecasts.csv")), first)

  # The next week is appended below, and the old lines are untouched.
  mp_log_week(fc_week("2026-12-14"), latest_week("2026-12-14", c("alert", "watch")), dir,
              as.Date("2026-12-15"))
  now <- readLines(file.path(dir, "forecasts.csv"))
  expect_equal(now[seq_along(first)], first)
  expect_equal(length(now), length(first) + 3)
  log <- mp_read_log(dir)
  expect_equal(nrow(log$alerts), 3)
  expect_s3_class(log$forecasts$target_week, "Date")
})

test_that("a log whose columns changed is not appended to", {
  dir <- withr::local_tempdir()
  writeLines("a,b\n1,2", file.path(dir, "forecasts.csv"))
  expect_error(mp_log_week(fc_week("2026-12-07"), latest_week("2026-12-07"), dir), "refusing")
})

test_that("logged forecasts are scored once their week has a real price", {
  dir <- withr::local_tempdir()
  mp_log_week(fc_week("2026-12-07"), latest_week("2026-12-07"), dir)
  weekly <- tibble::tibble(
    series_id = c("onion_a", "onion_a", "onion_a", "tomato_b", "tomato_b"),
    week = as.Date(c("2026-12-07", "2026-12-14", "2026-12-21", "2026-12-07", "2026-12-14")),
    value = c(1900, 2200, 2000, 2000, 2500),
    filled = c(FALSE, FALSE, FALSE, FALSE, TRUE)      # tomato's outcome was gap-filled
  )
  s <- mp_score_log(mp_read_log(dir), weekly)
  h1 <- s[s$h == 1, ]
  expect_equal(h1$logged, 2L)
  expect_equal(h1$scored, 1L)                          # the filled week does not count
  expect_equal(h1$mape, abs(2000 / 2200 - 1))
  expect_equal(h1$mape_naive, abs(1900 / 2200 - 1))
  expect_equal(h1$coverage, 1)                         # 2200 is inside 1800-2200
  expect_equal(s$scored[s$h == 2], 1L)
  expect_equal(nrow(mp_score_log(list(forecasts = tibble::tibble()), weekly)), 0)
})

test_that("the alert record counts how often alerts held", {
  wk <- seq(as.Date("2015-01-05"), by = 7, length.out = 30)
  mk <- function(id, sig, value) tibble::tibble(
    series_id = id, week = wk, value = value, norm_value = 1000, filled = FALSE,
    signal = sig, direction = ifelse(sig == "alert", "spike", NA), z = ifelse(sig == "alert", 3, 0),
    run_weeks = 0L)
  sig <- rep("normal", 30)
  sig[c(5:7, 15)] <- "alert"                    # two alert episodes
  v <- rep(1000, 30)
  v[5:10] <- 1600                               # first one held 4 weeks later
  v[15] <- 1500                                 # second was a blip
  s <- dplyr::bind_rows(mk("onion_a", sig, v))
  panel <- tibble::tibble(series_id = "onion_a", commodity = "Onion")
  r <- mp_alert_record(s, panel, since = "2000-01-01")
  on <- r[r$commodity == "Onion" & r$direction == "spike", ]
  expect_equal(on$alerts, 2L)
  expect_equal(on$held, 0.5)
  expect_equal(r$alerts[r$commodity == "All"], 2L)
})
