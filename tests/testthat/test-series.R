panel_two <- function() {
  tibble::tibble(
    series_id = c("onion_lasalgaon", "tomato_kolar"),
    commodity = c("Onion", "Tomato"),
    live_state = c("Maharashtra", "Karnataka"),
    live_market = c("Lasalgaon", "Kolar")
  )
}

test_that("live rows are appended only after CEDA's last date", {
  history <- tibble::tibble(
    series_id = "onion_lasalgaon",
    date = as.Date(c("2025-10-29", "2025-10-30")),
    modal_price = c(1000, 1100)
  )
  live <- tibble::tibble(
    state = "Maharashtra", market = c("Lasalgaon", "Lasalgaon", "Lasalgaon", "Nowhere"),
    commodity = "Onion",
    arrival_date = as.Date(c("2025-10-30", "2026-12-19", "2026-12-19", "2026-12-19")),
    modal_price = c(9999, 2400, 2600, 5000)
  )
  d <- mp_series_daily(panel_two(), history, live)
  expect_equal(d$date, as.Date(c("2025-10-29", "2025-10-30", "2026-12-19")))
  expect_equal(d$modal_price, c(1000, 1100, 2500)) # overlap ignored, lots combined
  expect_equal(d$source, c("ceda", "ceda", "agmarknet"))
  expect_equal(d$n_lots[3], 2)
})

test_that("live data alone works and name matching ignores case and spaces", {
  live <- tibble::tibble(state = "KARNATAKA", market = " kolar", commodity = "tomato",
                         arrival_date = as.Date("2026-12-19"), modal_price = 1300)
  d <- mp_series_daily(panel_two(), live = live)
  expect_equal(d$series_id, "tomato_kolar")
})

test_that("'APMC' before or after a live market name is ignored, sub-yards are not", {
  live <- tibble::tibble(
    state = c("Maharashtra", "Karnataka", "Maharashtra"),
    market = c("APMC Lasalgaon", "Kolar APMC", "Lasalgaon(Niphad)"),
    commodity = c("Onion", "Tomato", "Onion"),
    arrival_date = as.Date("2026-12-19"), modal_price = c(2400, 1300, 9999)
  )
  d <- mp_series_daily(panel_two(), live = live)
  expect_equal(sort(d$series_id), c("onion_lasalgaon", "tomato_kolar"))
  expect_equal(d$modal_price[d$series_id == "onion_lasalgaon"], 2400)
})

test_that("non-positive and missing prices are dropped", {
  history <- tibble::tibble(series_id = "tomato_kolar",
                            date = as.Date(c("2020-01-01", "2020-01-02", "2020-01-03")),
                            modal_price = c(0, NA, 1200))
  expect_equal(nrow(mp_series_daily(panel_two(), history)), 1)
})

test_that("weekly series start on Monday and use the median of reported days", {
  daily <- tibble::tibble(
    series_id = "s",
    date = as.Date(c("2026-12-14", "2026-12-16", "2026-12-20", "2026-12-21")),
    modal_price = c(100, 300, 200, 500)
  )
  w <- mp_weekly_series(daily)
  expect_equal(w$week, as.Date(c("2026-12-14", "2026-12-21")))
  expect_equal(w$value, c(200, 500))
  expect_equal(w$n_days, c(3, 1))
})

test_that("short gaps are interpolated on the log scale, long gaps are not", {
  weeks <- seq(as.Date("2024-01-01"), by = 7, length.out = 12)
  keep <- c(1, 2, 5, 6, 12) # 2-week gap, then 5-week gap
  daily <- tibble::tibble(series_id = "s", date = weeks[keep],
                          modal_price = c(100, 100, 400, 400, 400))
  w <- mp_weekly_series(daily, max_gap = 3)
  expect_equal(nrow(w), 12)
  expect_equal(w$value[3:4], c(100 * 4^(1/3), 100 * 4^(2/3)), tolerance = 1e-8)
  expect_true(all(w$filled[3:4]))
  expect_true(all(is.na(w$value[7:11])))
})

test_that("a single implausible week is blanked but a final spike is kept", {
  set.seed(1)
  weeks <- seq(as.Date("2024-01-01"), by = 7, length.out = 30)
  price <- 1000 * exp(rnorm(30, 0, 0.05))
  price[15] <- price[15] * 10   # typo: one extra zero
  price[30] <- price[30] * 10   # real spike in the latest week
  w <- mp_weekly_series(tibble::tibble(series_id = "s", date = weeks, modal_price = price))
  expect_true(w$implausible[15])
  expect_true(w$filled[15]) # and the hole is then interpolated
  expect_false(w$implausible[30])
  expect_equal(w$value[30], price[30])
})

test_that("arrivals are summed per market and day", {
  h <- tibble::tibble(series_id = "s", date = as.Date(c("2020-01-01", "2020-01-01")),
                      arrivals_tonnes = c(10, 15))
  expect_equal(mp_arrivals_daily(NULL, h)$arrivals_tonnes, 25)
})

test_that("repeated prices are marked after max_repeat identical reports", {
  expect_equal(flag_repeats(c(5, 5, 5, 5, 5, 6), 3), c(FALSE, FALSE, FALSE, TRUE, TRUE, FALSE))
  # A week with no report does not break the run.
  expect_equal(flag_repeats(c(5, 5, 5, NA, 5, 5), 3), c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE))
  expect_equal(flag_repeats(c(5, 5, 5, NA, 5, 5, 5, NA, 5), 3), c(rep(FALSE, 3), FALSE, TRUE, TRUE, TRUE, FALSE, TRUE))
  # Prices that change are never marked, whatever max_repeat is.
  expect_false(any(flag_repeats(c(1, 2, 3, 4), 1)))
  expect_equal(flag_repeats(c(5, 5, 5), Inf), c(FALSE, FALSE, FALSE))
  expect_equal(flag_repeats(numeric(0), 3), logical(0))
  expect_equal(flag_repeats(7, 3), FALSE)
  expect_equal(flag_repeats(c(NA, NA), 1), c(FALSE, FALSE))
  expect_error(flag_repeats(c(1, 2), 0), "at least 1")
  expect_error(flag_repeats(c(1, 2), NA), "at least 1")
})

test_that("mp_weekly_series marks repeats but keeps the history unbroken", {
  days <- seq(as.Date("2024-01-01"), by = "week", length.out = 20)
  daily <- data.frame(series_id = "s", date = days,
                      modal_price = c(rep(1000, 3), rep(200, 8), 1000 + 10 * (1:9)))
  w0 <- mp_weekly_series(daily)
  expect_false(any(w0$repeated))
  w <- mp_weekly_series(daily, max_repeat = 3)
  expect_equal(which(w$repeated), 7:11)
  # Nothing is blanked or interpolated: the series is exactly as reported.
  expect_equal(w$value, w0$value)
  expect_equal(w$filled, w0$filled)
  expect_true("repeated" %in% names(mp_weekly_series(daily[0, ], max_repeat = 3)))
})

test_that("a repeated price is not a current reading in the all-India view", {
  days <- seq(as.Date("2020-01-06"), by = "week", length.out = 170)
  set.seed(4)
  p <- round(1000 * exp(0.3 * sin(2 * pi * seq_along(days) / 52) + cumsum(rnorm(170, 0, 0.03))))
  p[161:170] <- p[160]   # the last ten weeks repeat one price
  daily <- data.frame(series_id = "potato|s|m", date = days, modal_price = p)
  info <- data.frame(series_id = "potato|s|m", commodity = "Potato", state = "S", district = "D",
                     market = "M", first_date = min(days), last_date = max(days), former_name = NA)
  lat0 <- mp_india_latest(mp_detect_shocks(mp_weekly_series(daily), min_weeks = 104), info)
  expect_equal(lat0$weeks_since_data, 0)
  lat <- mp_india_latest(mp_detect_shocks(mp_weekly_series(daily, max_repeat = 3), min_weeks = 104), info)
  # The latest real reading is week 163 (the third repeat), seven weeks old: too old to list.
  expect_equal(nrow(lat), 0)
})

test_that("mp_data_quality lists impossible and repeated prices by market", {
  p <- data.frame(state = "S", market = "M", commodity = "Potato", modal_price = 1000,
                  arrival_date = as.Date("2026-01-05"))
  attr(p, "implausible") <- data.frame(state = "S", market = c("Bad", "Bad"), commodity = "Onion",
                                       modal_price = c("0.01", "0.02"),
                                       arrival_date = as.Date(c("2026-01-05", "2026-01-12")))
  days <- seq(as.Date("2025-06-02"), by = "week", length.out = 12)
  daily <- data.frame(series_id = "potato|s|m", date = days, modal_price = c(900, rep(200, 8), 950, 960, 970))
  w <- mp_weekly_series(daily, max_repeat = 3)
  info <- data.frame(series_id = "potato|s|m", commodity = "Potato", state = "S", market = "M")
  dq <- mp_data_quality(p, w, info, keep_weeks = Inf)
  expect_equal(dq$rule, c("impossible_price", "repeated_price"))
  expect_equal(dq$n, c(2L, 5L))
  expect_equal(dq$typical_price, c(0.01 + 0.005, 200))
  expect_equal(dq$market[2], "M")
  p0 <- p[0, ]; attr(p0, "implausible") <- NULL
  expect_equal(nrow(mp_data_quality(p0)), 0)
  expect_named(mp_data_quality(p0), c("rule", "commodity", "state", "market", "n", "first", "last", "typical_price"))
})
