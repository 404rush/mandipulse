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
})

test_that("recent keeps the last weeks of every series", {
  s <- dplyr::bind_rows(synth_weekly(n = 300, series_id = "a"), synth_weekly(n = 300, series_id = "b"))
  r <- mp_recent(s, 52)
  expect_equal(nrow(r), 104)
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
