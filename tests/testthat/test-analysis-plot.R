test_that("episodes group consecutive flagged weeks and keep only those with an alert", {
  wk <- seq(as.Date("2024-01-01"), by = 7, length.out = 8)
  shocks <- tibble::tibble(
    series_id = "s", week = wk,
    signal = c("normal", "watch", "alert", "watch", "normal", "watch", "watch", "normal"),
    direction = c(NA, "spike", "spike", "spike", NA, "crash", "crash", NA),
    z = c(0, 2.2, 3.5, 2.1, 0, -2.1, -2.4, 0),
    pct_vs_norm = c(0, 0.4, 0.9, 0.3, 0, -0.3, -0.35, 0)
  )
  ep <- mp_shock_episodes(shocks)
  expect_equal(nrow(ep), 1) # the crash never reached alert
  expect_equal(ep$start, wk[2])
  expect_equal(ep$end, wk[4])
  expect_equal(ep$weeks, 3)
  expect_equal(ep$peak_week, wk[3])
  expect_equal(ep$peak_pct_vs_norm, 0.9)
})

test_that("a missing week splits an episode", {
  wk <- as.Date("2024-01-01") + 7 * c(0, 1, 3)
  shocks <- tibble::tibble(series_id = "s", week = wk, signal = "alert",
                           direction = "spike", z = 4, pct_vs_norm = 1)
  expect_equal(nrow(mp_shock_episodes(shocks)), 2)
})

test_that("analysis tables are written as rounded CSVs", {
  dir <- withr::local_tempdir()
  paths <- mp_write_analysis(list(a = data.frame(x = 1 / 3, d = as.Date("2026-12-14"))), dir)
  expect_equal(basename(paths), "a.csv")
  back <- utils::read.csv(paths)
  expect_equal(back$x, 0.3333)
  expect_equal(back$d, "2026-12-14")

  paths <- mp_write_analysis(list(b = data.frame(granger_q_a_to_b = 2.9e-18, corr = 0.123456)), dir)
  back <- utils::read.csv(paths)
  expect_equal(back$granger_q_a_to_b, 2.9e-18) # tiny p-values survive
  expect_equal(back$corr, 0.1235)
})

test_that("recent keeps the last weeks of every series", {
  s <- dplyr::bind_rows(synth_weekly(n = 300, series_id = "a"), synth_weekly(n = 300, series_id = "b"))
  r <- mp_recent(s, 52)
  expect_equal(nrow(r), 104)
})

test_that("blank margins are trimmed from a padded logo", {
  img <- array(1, c(100, 100, 3))        # white square...
  img[45:54, 10:89, ] <- 0.2             # ...with a wide dark logo inside
  trimmed <- mandipulse:::trim_image(img)
  expect_equal(dim(trimmed), c(10, 80, 3))

  rgba <- array(0, c(50, 50, 4))         # transparent square
  rgba[20:29, 5:44, 1:3] <- 0.9
  rgba[20:29, 5:44, 4] <- 1              # light but opaque logo
  rgba[1:5, 1:5, 1:3] <- 0.1             # dark but fully transparent corner
  expect_equal(dim(mandipulse:::trim_image(rgba)), c(10, 40, 4))
})

test_that("the chart builds for a commodity and skips one with no data", {
  skip_if_not_installed("ggplot2")
  s <- mp_detect_shocks(synth_weekly(series_id = "tomato_a", seed = 3,
                                     shock = log(2.2), shock_weeks = 3))
  panel <- tibble::tibble(series_id = "tomato_a", commodity = "Tomato",
                          role = "producer", live_market = "Kolar")
  p <- mp_plot_shocks(s, panel, "Tomato", caption = "test")
  expect_s3_class(p, "ggplot")
  expect_null(mp_plot_shocks(s, panel, "Onion"))
})

test_that("the event check scores catches, delay and false alarms", {
  # One market with a crisis planted in a known window, quiet elsewhere.
  w <- synth_weekly(n = 600, series_id = "tomato_a", seed = 11, start = as.Date("2008-01-07"))
  crisis <- w$week >= as.Date("2017-07-03") & w$week <= as.Date("2017-08-28")
  w$value[crisis] <- w$value[crisis] * 3
  s <- mp_detect_shocks(w)
  panel <- tibble::tibble(series_id = "tomato_a", commodity = "Tomato")
  events <- tibble::tibble(commodity = "Tomato", from = as.Date("2017-07-01"),
                           to = as.Date("2017-08-31"), note = "test")
  chk <- mp_event_check(s, panel, events, thresholds = c(2.25, 100))
  expect_equal(chk$cases, c(1, 1))
  expect_equal(chk$share_caught, c(1, 0))
  expect_lte(chk$median_weeks_after_start[1], 1)
  # Gaussian noise crosses z = 2.25 upward in ~1.2% of weeks: ~0.6 episodes a year.
  expect_lt(chk$false_alarms_per_market_year[1], 1)
  expect_equal(chk$false_alarm_weeks_pct[2], 0)
})

test_that("the shipped list of known crises is readable", {
  ev <- mp_known_events()
  expect_true(all(ev$from < ev$to))
  expect_setequal(unique(ev$commodity), c("Onion", "Tomato", "Potato"))
})
