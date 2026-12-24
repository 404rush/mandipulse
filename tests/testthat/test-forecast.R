bt_cache <- local({
  bt <- NULL
  function() {
    if (is.null(bt)) bt <<- mp_backtest(ripple_markets(), ripple_panel, start = "2012-01-02")
    bt
  }
})

test_that("the backtest produces every model for every horizon", {
  bt <- bt_cache()
  expect_setequal(unique(bt$model), mp_forecast_models())
  expect_setequal(unique(bt$h), 1:4)
  expect_true(all(bt$origin >= as.Date("2012-01-02")))
  expect_true(all(bt$lo <= bt$pred & bt$pred <= bt$hi, na.rm = TRUE))
})

test_that("mean reversion beats 'no change' on a mean-reverting market", {
  s <- mp_backtest_summary(mp_backtest(ripple_markets(), ripple_panel)[0, ])
  expect_equal(nrow(s), 0)
  s <- mp_backtest_summary(bt_cache())
  hub4 <- s[s$series_id == "onion_hub" & s$h == 4, ]
  expect_gt(hub4$skill[hub4$model == "reversion"], 0.1)
  expect_equal(hub4$skill[hub4$model == "naive"], 0)
})

test_that("the ripple model uses the hub to forecast the city", {
  bt <- bt_cache()
  expect_equal(unique(bt$leader[bt$model == "ripple" & bt$series_id == "onion_city"]), "onion_hub")
  s <- mp_backtest_summary(bt)
  city2 <- s[s$series_id == "onion_city" & s$h == 2, ]
  expect_gt(city2$skill[city2$model == "ripple"],
            city2$skill[city2$model == "reversion"] + 0.15)
  chosen <- mp_choose_models(s)
  expect_equal(chosen$model[chosen$series_id == "onion_city"], "ripple")
})

test_that("80% intervals cover about 80% of outcomes", {
  s <- mp_backtest_summary(bt_cache(), by = c("model", "h"))
  cov <- s$coverage[s$model %in% c("reversion", "ripple")]
  # Out-of-sample intervals land near 80% (76-78% over ten simulated datasets).
  expect_true(all(cov > 0.72 & cov < 0.88))
})

test_that("forecasts never use data from after their origin", {
  w <- ripple_markets(n = 420)
  cut <- as.Date("2014-06-02")
  before <- mp_backtest(w, ripple_panel, start = "2012-01-02", end = cut - 7 * 8)

  w2 <- w
  later <- w2$week >= cut
  w2$value[later] <- w2$value[later] * exp(rnorm(sum(later), 0, 1)) # wreck the future
  after <- mp_backtest(w2, ripple_panel, start = "2012-01-02", end = cut - 7 * 8)

  # Same origins, same predictions and intervals; only targets past the cut
  # could differ, and none of these reach it.
  key <- c("series_id", "origin", "h", "model")
  m <- merge(before, after, by = key)
  expect_equal(nrow(m), nrow(before))
  expect_equal(m$pred.x, m$pred.y)
  expect_equal(m$lo.x, m$lo.y)
})

test_that("latest forecasts skip stale markets and fall back after a gap", {
  w <- ripple_markets()
  last <- max(w$week)
  # The city stopped reporting 10 weeks ago.
  w <- w[!(w$series_id == "onion_city" & w$week > last - 70), ]
  # The hub has a long gap, then a single new week.
  hub <- w$series_id == "onion_hub"
  w$value[hub & w$week > last - 7 * 40 & w$week < last] <- NA
  fc <- mp_forecast_latest(w, ripple_panel)
  expect_equal(unique(fc$series_id), "onion_hub")
  expect_equal(fc$h, 1:4)
  expect_equal(unique(fc$model), "sa_naive")
  expect_match(fc$note[1], "blend unavailable")
  expect_true(all(fc$lo < fc$forecast & fc$forecast < fc$hi))
  expect_equal(fc$target_week, last + 7 * (1:4))
})

test_that("blend is the average of 'no change' and the ripple forecast", {
  bt <- bt_cache()
  city <- bt[bt$series_id == "onion_city" & bt$h == 3, ]
  wide <- tidyr::pivot_wider(city[, c("origin", "model", "pred")],
                             names_from = "model", values_from = "pred")
  expect_equal(wide$blend, (wide$naive + wide$ripple) / 2)
  hub <- bt[bt$series_id == "onion_hub" & bt$h == 3, ]
  wide <- tidyr::pivot_wider(hub[, c("origin", "model", "pred")],
                             names_from = "model", values_from = "pred")
  expect_equal(wide$blend, (wide$naive + wide$reversion) / 2) # no leader
})

test_that("the ARIMA benchmark finds momentum where weekly changes persist", {
  # Seasonally adjusted price whose weekly changes are AR(1) with phi 0.6:
  # carrying the latest change forward must beat "no change".
  set.seed(8)
  n <- 520
  week <- seq(as.Date("2010-01-04"), by = 7, length.out = n)
  woy <- as.integer(format(week, "%V"))
  dy <- as.numeric(stats::filter(rnorm(n, 0, 0.04), 0.6, method = "recursive"))
  y <- log(1500) + 0.2 * sin(2 * pi * woy / 52) + cumsum(dy)
  w <- tibble::tibble(series_id = "potato_x", week = week, value = exp(y), n_days = 5L,
                      filled = FALSE, implausible = FALSE)
  bt <- mp_backtest(w, tibble::tibble(series_id = "potato_x", commodity = "Potato"),
                    start = "2014-01-06", horizons = 1)
  mae <- function(m) mean(abs(bt$actual[bt$model == m] - bt$pred[bt$model == m]))
  # Compared with the same seasonally adjusted forecast without momentum,
  # ARIMA cuts errors (about 8% here; a noisy seasonal estimate hides the
  # rest, which is why plain "no change" stays hard to beat).
  expect_gt(1 - mae("arima") / mae("sa_naive"), 0.05)
  # ETS cannot use momentum: it does no better than the seasonal forecast.
  expect_gte(mae("ets"), mae("sa_naive") - 1e-9)
})

test_that("the interval score rewards narrow intervals that hold the outcome", {
  expect_equal(interval_score(0, -0.1, 0.1), 0.2)
  expect_equal(interval_score(0.3, -0.1, 0.1), 0.2 + 10 * 0.2)
  expect_equal(interval_score(-0.2, -0.1, 0.1), 0.2 + 10 * 0.1)
  s <- mp_backtest_summary(bt_cache(), by = "model")
  expect_true(all(s$interval_score > 0))
})

test_that("the accuracy breakdown matches the summary and tests significance", {
  bt <- bt_cache()
  br <- mp_accuracy_breakdown(bt, ripple_panel)
  s <- mp_backtest_summary(bt, by = c("model", "h"))
  all <- br[br$group_type == "all", ]
  for (h in 1:4) {
    expect_equal(all$skill[all$h == h], s$skill[s$model == "blend" & s$h == h])
    expect_equal(all$mape[all$h == h], s$mape[s$model == "blend" & s$h == h])
    expect_equal(all$mape_naive[all$h == h], s$mape[s$model == "naive" & s$h == h])
  }
  expect_setequal(br$group[br$group_type == "season"], c("June to November", "December to May"))
  # On these mean-reverting markets the blend's 4-week gain is large and
  # clearly not luck.
  expect_lt(all$dm_p[all$h == 4], 0.001)
  # Comparing a model with itself: no difference, so no p-value.
  expect_true(is.na(mp_accuracy_breakdown(bt, ripple_panel, model = "naive")$dm_p[1]))
})

test_that("the Diebold-Mariano test is near uniform under no difference", {
  set.seed(5)
  origins <- seq(as.Date("2015-01-05"), by = 7, length.out = 300)
  p <- replicate(200, dm_test(rnorm(300), origins, 1))
  expect_lt(abs(mean(p < 0.05) - 0.05), 0.04)
  expect_lt(dm_test(rnorm(300, 0.3), origins, 1), 0.001)
})
