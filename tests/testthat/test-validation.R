# A tiny shocks table: weeks, z-scores and gaps for two onion markets.
toy_shocks <- function(z_a, z_b, start = as.Date("2015-01-05")) {
  n <- length(z_a)
  wk <- seq(start, by = 7, length.out = n)
  mk <- function(id, z) tibble::tibble(series_id = id, week = wk, z = z,
                                       pct_vs_norm = ifelse(z > 0, 0.4, -0.1), status = "ok")
  dplyr::bind_rows(mk("onion_a", z_a), mk("onion_b", z_b))
}
toy_panel <- tibble::tibble(series_id = c("onion_a", "onion_b"), commodity = "Onion")

test_that("recall, precision and leave-one-out are computed correctly", {
  n <- 200
  z_a <- rep(0, n)
  z_b <- rep(0, n)
  # Crisis 1 (weeks 20-25): both markets hit z 3. Crisis 2 (weeks 100-105):
  # only market a, at z 2. One false alarm at z 2.6 in market b (week 150).
  z_a[21:24] <- 3
  z_b[21:24] <- 3
  z_a[101:104] <- 2
  z_b[150:151] <- 2.6
  s <- toy_shocks(z_a, z_b)
  wk <- s$week[1:n]
  events <- tibble::tibble(commodity = "Onion", from = wk[c(20, 100)], to = wk[c(25, 105)],
                           note = c("first", "second"))
  v <- mp_event_validation(s, toy_panel, events, thresholds = c(1.5, 2.5), since = "2000-01-01")
  th <- v$thresholds
  # At 1.5: cases caught = a1, b1, a2 (b2 never moves) -> 3/4; episodes =
  # a1, b1, a2, b-false -> 3 of 4 inside a crisis.
  expect_equal(th$recall[th$z_threshold == 1.5], 3 / 4)
  expect_equal(th$precision[th$z_threshold == 1.5], 3 / 4)
  # At 2.5: caught a1, b1 -> 2/4; episodes a1, b1, b-false -> 2/3.
  expect_equal(th$recall[th$z_threshold == 2.5], 2 / 4)
  expect_equal(th$precision[th$z_threshold == 2.5], 2 / 3)

  loo <- v$leave_one_out
  # Without crisis 2, its alarm at z 2 counts as false: 2.5 has better F1
  # (1 and 2/3, against 1 and 1/2), and then crisis 2 is missed.
  expect_equal(loo$threshold_chosen_without_it[loo$event == "second"], 2.5)
  expect_equal(loo$share_caught[loo$event == "second"], 0)
  # Without crisis 1, 1.5 catches crisis 2; crisis 1 is still caught at 1.5.
  expect_equal(loo$threshold_chosen_without_it[loo$event == "first"], 1.5)
  expect_equal(loo$share_caught[loo$event == "first"], 1)
  expect_equal(loo$median_weeks_after_start[loo$event == "first"], 1)
})

test_that("a shortfall that leads spikes shows a lift above 1", {
  n <- 400
  wk <- seq(as.Date("2010-01-04"), by = 7, length.out = n)
  sig <- function(dir) ifelse(is.na(dir), "normal", "watch")
  price_dir <- rep(NA_character_, n)
  arr_dir <- rep(NA_character_, n)
  # Every 50 weeks: arrivals fall at week k, prices spike 3 weeks later.
  for (k in seq(30, 380, by = 50)) {
    arr_dir[k:(k + 2)] <- "shortfall"
    price_dir[(k + 3):(k + 5)] <- "spike"
  }
  ps <- tibble::tibble(series_id = "onion_a", week = wk, signal = sig(price_dir),
                       direction = price_dir)
  as <- tibble::tibble(series_id = "onion_a", week = wk, signal = sig(arr_dir),
                       direction = arr_dir)
  out <- mp_arrival_check(ps, as, toy_panel)
  all <- out[out$commodity == "All", ]
  expect_equal(all$shortfall_starts, 8L)
  expect_equal(all$spike_after_shortfall, 1)
  expect_equal(all$median_lead_weeks, 3)
  expect_gt(all$lift, 3)

  # Shortfalls unrelated to spikes: lift near or below 1.
  as2 <- as
  as2$direction <- dplyr::lead(as$direction, 25)
  as2$signal <- sig(as2$direction)
  out2 <- mp_arrival_check(ps, as2, toy_panel)
  expect_lt(out2$lift[out2$commodity == "All"], 1.5)
})
