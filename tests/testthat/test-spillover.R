# Two markets where B follows A's seasonally adjusted moves two weeks later.
leader_pair <- function(seed = 21, n = 600, lag = 2) {
  set.seed(seed)
  week <- seq(as.Date("2008-01-07"), by = 7, length.out = n)
  woy <- as.integer(format(week, "%V"))
  common <- cumsum(rnorm(n + lag, 0, 0.06)) # random-walk shocks at A
  a <- log(1000) + 0.3 * sin(2 * pi * woy / 52) + common[(lag + 1):(n + lag)] + rnorm(n, 0, 0.02)
  b <- log(1400) + 0.2 * cos(2 * pi * woy / 52) + common[1:n] + rnorm(n, 0, 0.02)
  mk <- function(id, y) tibble::tibble(series_id = id, week = week, value = exp(y),
                                       n_days = 5L, filled = FALSE, implausible = FALSE)
  dplyr::bind_rows(mk("onion_a", a), mk("onion_b", b))
}

pair_panel <- tibble::tibble(series_id = c("onion_a", "onion_b"),
                             commodity = "Onion", role = c("producer", "consumer"),
                             live_market = c("A", "B"))

test_that("a two-week lead is found and Granger runs one way only", {
  sp <- mp_spillovers(leader_pair(), pair_panel)
  expect_equal(nrow(sp), 1)
  expect_equal(sp$best_lag, 2)
  expect_gt(sp$corr_best, 0.8)
  expect_lt(sp$granger_q_a_to_b, 0.001)
  expect_gt(sp$granger_q_b_to_a, 0.05)
  expect_equal(sp$leader, "onion_a")
  expect_equal(sp$pass_through_a_to_b, 1, tolerance = 0.1) # full pass-through
})

test_that("independent markets show no leader", {
  w <- leader_pair(seed = 22)
  set.seed(5)
  b <- w$series_id == "onion_b"
  w$value[b] <- w$value[b][sample(sum(b))] # scramble B's timing
  sp <- mp_spillovers(w, pair_panel)
  expect_equal(sp$leader, "none")
  expect_lt(abs(sp$corr_same_week), 0.15)
})

test_that("interpolated weeks are not used", {
  w <- leader_pair()
  w$filled[w$series_id == "onion_b"][seq(1, 600, by = 2)] <- TRUE
  sp <- mp_spillovers(w, pair_panel)
  # Every other week of B is dropped, so no consecutive pair is left.
  expect_equal(nrow(sp), 0)
})

test_that("a leader on alert names the markets that usually follow", {
  sp <- tibble::tibble(
    commodity = "Onion", market_a = c("onion_a", "onion_c"), market_b = c("onion_b", "onion_a"),
    best_lag = c(1L, -2L), pass_through_a_to_b = c(0.7, 0.2), pass_through_b_to_a = c(0.3, 0.6),
    leader = c("onion_a", "onion_a")
  )
  latest <- tibble::tibble(
    series_id = c("onion_a", "onion_b", "onion_c"), commodity = "Onion",
    signal = c("alert", "normal", "normal"), direction = c("spike", NA, NA),
    pct_vs_norm = c(0.9, 0.1, 0.05), weeks_since_data = 0L, status = "ok"
  )
  rw <- mp_ripple_watch(latest, sp)
  expect_equal(rw$follower, c("onion_b", "onion_c"))
  expect_equal(rw$lag_weeks, c(1L, 2L))
  expect_equal(rw$pass_through, c(0.7, 0.6))
  expect_equal(rw$follower_pct_vs_norm, c(0.1, 0.05))

  latest$weeks_since_data[1] <- 10L # stale signal: nothing to report
  expect_equal(nrow(mp_ripple_watch(latest, sp)), 0)
})

test_that("lagged correlation follows the sign convention", {
  a <- c(1, 0, 0, 1, 0, 1, 1, 0, 0, 1, 0, 1, 1, 1, 0, 0, 1, 0, 1, 0)
  a <- rep(a, 3) + seq_len(60) / 1000
  b <- c(NA, NA, a[1:58]) # b[t] = a[t - 2]
  expect_equal(mandipulse:::lagged_cor(a, b, 2), 1)
  expect_lt(mandipulse:::lagged_cor(a, b, -2), 1)
})
