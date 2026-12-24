test_that("the seasonal profile recovers the true cycle", {
  w <- synth_weekly(amp = 0.35, noise = 0.03)
  prof <- mp_seasonal_profile(w$week, w$value)
  expect_length(prof, 52)
  expect_equal(mean(prof), 0, tolerance = 1e-10)
  truth <- 0.35 * sin(2 * pi * (1:52) / 52)
  expect_gt(cor(prof, truth), 0.95)
})

test_that("short histories get no profile and are marked as such", {
  w <- synth_weekly(n = 100)
  expect_null(mp_seasonal_profile(w$week, w$value))
  s <- mp_detect_shocks(w)
  expect_true(all(s$status == "insufficient_history"))
  expect_true(all(is.na(s$z)))
})

test_that("a quiet series raises almost no alerts", {
  s <- mp_detect_shocks(synth_weekly(seed = 2), watch = 2, alert = 3)
  ok <- s[s$status == "ok", ]
  expect_lt(mean(ok$signal == "alert"), 0.01)
  expect_lt(mean(ok$signal != "normal"), 0.06)
})

test_that("steady drift (like inflation) does not bias the readings", {
  z <- unlist(lapply(1:10, function(seed) {
    s <- mp_detect_shocks(synth_weekly(seed = seed))
    s$z[s$status == "ok"]
  }))
  expect_lt(abs(mean(z)), 0.1)
})

test_that("a price spike in the latest weeks is caught, sized and counted", {
  quiet <- utils::tail(mp_detect_shocks(synth_weekly(seed = 3)), 1)
  s <- mp_detect_shocks(synth_weekly(seed = 3, shock = log(2.2), shock_weeks = 3))
  last <- s[nrow(s), ]
  expect_equal(last$signal, "alert")
  expect_equal(last$direction, "spike")
  expect_equal(last$run_weeks, 3L)
  # The same week without the shock already had some noise; the shock
  # multiplies the price by 2.2 on top of that.
  expect_equal((1 + last$pct_vs_norm) / (1 + quiet$pct_vs_norm), 2.2, tolerance = 0.03)
  expect_equal(last$confidence, "high")
})

test_that("the baseline skips recent weeks, so a building shock stays visible", {
  s <- mp_detect_shocks(synth_weekly(seed = 4, shock = log(2), shock_weeks = 4))
  expect_true(all(s$signal[(nrow(s) - 3):nrow(s)] == "alert"))
})

test_that("crashes are labelled, and arrivals can use their own labels", {
  w <- synth_weekly(seed = 5, shock = log(0.4), shock_weeks = 2)
  expect_equal(utils::tail(mp_detect_shocks(w)$direction, 1), "crash")
  a <- mp_detect_shocks(w, labels = c(up = "glut", down = "shortfall"))
  expect_equal(utils::tail(a$direction, 1), "shortfall")
})

test_that("small moves on a very stable series are not flagged", {
  w <- synth_weekly(seed = 6, noise = 0.005, shock = log(1.08), shock_weeks = 1)
  last <- utils::tail(mp_detect_shocks(w), 1)
  expect_gt(abs(last$z), 3)          # statistically unusual...
  expect_equal(last$signal, "normal") # ...but under the 15% floor
})

test_that("after a long gap the old baseline is carried forward with low confidence", {
  hist <- synth_weekly(n = 520, seed = 7)
  # 60-week gap, then 6 weeks of new data at the expected level
  new_weeks <- seq(max(hist$week) + 7 * 61, by = 7, length.out = 6)
  new <- synth_weekly(n = 586, seed = 7)
  new <- new[new$week %in% seq(hist$week[1], by = 7, length.out = 586)[581:586], ]
  new$week <- new_weeks
  gap <- tibble::tibble(series_id = "s", week = seq(max(hist$week) + 7, by = 7, length.out = 60),
                        value = NA_real_, n_days = 0L, filled = FALSE, implausible = FALSE)
  w <- dplyr::bind_rows(hist, gap, new)

  s <- mp_detect_shocks(w)
  tail6 <- utils::tail(s, 6)
  expect_true(all(tail6$status == "ok"))
  expect_true(all(tail6$confidence == "low"))
  # The newest data in the baseline is from before the 60-week gap, and the
  # allowed spread has widened to reflect that.
  expect_true(all(tail6$baseline_age_weeks >= 55))
  fresh_sigma <- s$sigma[s$week == max(hist$week)]
  expect_true(all(tail6$sigma > fresh_sigma))
  expect_equal(utils::tail(hist_part <- s[s$week <= max(hist$week), ], 1)$baseline_age_weeks, 0L)
})

test_that("latest status covers every panel series and breadth counts current ones", {
  w <- dplyr::bind_rows(
    synth_weekly(series_id = "tomato_a", seed = 8, shock = log(2.5), shock_weeks = 2),
    synth_weekly(series_id = "tomato_b", seed = 9),
    synth_weekly(series_id = "onion_a", seed = 10, n = 400)
  )
  panel <- tibble::tibble(
    series_id = c("tomato_a", "tomato_b", "onion_a", "onion_missing"),
    commodity = c("Tomato", "Tomato", "Onion", "Onion"),
    role = "producer", live_market = c("A", "B", "C", "D")
  )
  latest <- mp_latest_status(mp_detect_shocks(w, watch = 2, alert = 3), panel)
  expect_equal(nrow(latest), 4)
  expect_equal(latest$status[latest$series_id == "onion_missing"], "no_data")
  expect_gt(latest$weeks_since_data[latest$series_id == "onion_a"], 100)
  expect_equal(latest$series_id[latest$commodity == "Tomato"][1], "tomato_a") # alerts first

  b <- mp_breadth(latest)
  tomato <- b[b$commodity == "Tomato", ]
  expect_equal(tomato$current, 2)
  expect_equal(tomato$alerts, 1)
  expect_equal(tomato$up, 1)
  expect_equal(tomato$median_pct_vs_norm,
               stats::median(latest$pct_vs_norm[latest$commodity == "Tomato"]))
  expect_equal(b$current[b$commodity == "Onion"], 0) # stale and missing excluded
})

test_that("a steep trend from short history is capped", {
  wk <- seq(as.Date("2023-01-02"), by = "week", length.out = 156)
  season <- sin(2 * pi * seq_along(wk) / 52) * 0.1
  falling <- exp(log(2000) - 0.6 * seq_along(wk) / 52 + season)   # -45% a year
  p <- mp_seasonal_profile(wk, falling, min_weeks = 104)
  expect_equal(exp(52 * attr(p, "drift")), 1 / 1.2, tolerance = 0.01)   # capped
  gentle <- exp(log(2000) + 0.05 * seq_along(wk) / 52 + season)   # +5% a year
  p2 <- mp_seasonal_profile(wk, gentle, min_weeks = 104)
  expect_equal(exp(52 * attr(p2, "drift")) - 1, exp(0.05) - 1, tolerance = 0.01)
})
