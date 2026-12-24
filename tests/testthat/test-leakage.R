# The strict test of "no future data": build everything from daily prices,
# once with all the data and once with everything from a cut-off date
# deleted, and check that nothing computed for before the cut-off changes.
# Unlike the test in test-forecast.R, this one deletes the future before
# the weekly series are built, so gap filling and outlier flags are tested
# too.

daily_from <- function(weekly, drop = character()) {
  d <- tibble::tibble(series_id = weekly$series_id, date = weekly$week,
                      modal_price = weekly$value)
  d[!paste(d$series_id, d$date) %in% drop, ]
}

test_that("forecasts made just before a cut-off ignore everything after it", {
  w <- ripple_markets(n = 420)
  cuts <- as.Date(c("2013-03-04", "2014-01-06", "2014-09-01", "2015-04-06"))
  # Gaps a forecaster meets: the hub misses the forecast week itself (its
  # value would be interpolated from the week after the cut-off) and the
  # city misses a week two weeks earlier.
  drop <- c(paste("onion_hub", cuts - 7), paste("onion_city", cuts - 21),
            paste("onion_hub", cuts - 70), paste("onion_hub", cuts - 63))
  full <- mp_weekly_series(daily_from(w, drop))
  for (cut in as.list(cuts)) {
    trunc <- mp_weekly_series(daily_from(w[w$week < cut, ], drop))
    Wf <- wide_log(full)
    Wt <- wide_log(trunc)
    rf <- match(cut - 7, Wf$weeks)
    rt <- match(cut - 7, Wt$weeks)
    j <- match("onion_city", Wf$ids)
    for (h in 1:4) {
      ff <- estimate_block(Wf, rf, ripple_panel, h)
      ft <- estimate_block(Wt, rt, ripple_panel, h)
      for (model in mp_forecast_models()) {
        a <- predict_vec(ff, Wf, j, rf, h, model, intervals = FALSE)[1, "pred"]
        b <- predict_vec(ft, Wt, j, rt, h, model, intervals = FALSE)[1, "pred"]
        expect_equal(a, b, label = paste(format(cut), model, "h", h))
      }
    }
  }
})

test_that("real-time shock scores do not change when later years change", {
  set.seed(9)
  week <- seq(as.Date("2012-01-02"), by = 7, length.out = 52 * 8)
  woy <- as.integer(format(week, "%V"))
  y <- 7.5 + 0.25 * sin(2 * pi * woy / 52) + cumsum(rnorm(length(week), 0, 0.01)) +
    rnorm(length(week), 0, 0.06)
  w <- tibble::tibble(series_id = "onion_x", week = week, value = exp(y), n_days = 5L,
                      filled = FALSE, implausible = FALSE)
  w$filled[c(300, 301)] <- TRUE

  a <- mp_detect_shocks(w, realtime = TRUE)
  w2 <- w
  late <- w2$week >= as.Date("2018-01-01")
  w2$value[late] <- w2$value[late] * 3            # a different future
  b <- mp_detect_shocks(w2, realtime = TRUE)
  before <- a$week < as.Date("2018-01-01")
  expect_equal(a$z[before], b$z[before])
  expect_equal(a$signal[before], b$signal[before])

  # The whole-history version does change: hindsight shapes its past norms.
  c1 <- mp_detect_shocks(w)
  c2 <- mp_detect_shocks(w2)
  pre <- c1$week < as.Date("2018-01-01")
  expect_false(isTRUE(all.equal(c1$z[pre], c2$z[pre])))

  # Nothing is scored before three years of history, and filled weeks
  # are never scored.
  expect_true(all(is.na(a$z[a$week < as.Date("2015-01-01")])))
  expect_true(any(!is.na(a$z[a$week >= as.Date("2016-01-01")])))
  expect_true(all(is.na(a$z[a$filled])))
  expect_true(all(is.na(a$signal[a$filled])))
})

test_that("the outlier filter keeps real crises", {
  # A tomato-style crisis: prices rise sixfold over five weeks, stay up for
  # six weeks, then fall. A filter that only looks back would delete the
  # peak; the centred filter keeps it and still drops a one-week typo.
  x <- c(rep(1000, 30), 1500, 2500, 4000, 5500, 6500, rep(6500, 5), 3000, 1500,
         rep(1000, 20))
  x[55] <- 9000                                    # one-week data error
  flags <- flag_implausible(x, 6)
  expect_false(any(flags[31:42]))
  expect_true(flags[55])
})
