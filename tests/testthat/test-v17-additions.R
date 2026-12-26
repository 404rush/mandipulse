# Data-quality grades, the forecast breakdown, the India map, network
# stability, rain at a distance and the policy events.

test_that("quality scores reward coverage and punish repeats and odd prices", {
  week <- seq(as.Date("2025-01-06"), by = 7, length.out = 52)
  mk <- function(id, value, repeated = FALSE, implausible = FALSE)
    tibble::tibble(series_id = id, week = week, value = value, filled = FALSE,
                   repeated = repeated, implausible = implausible)
  full <- mk("a", 1000)
  half <- mk("b", ifelse(seq_along(week) %% 2 == 0, 1000, NA))
  reps <- mk("c", 1000, repeated = seq_along(week) <= 26)
  odd <- mk("d", 1000, implausible = seq_along(week) <= 13)
  info <- tibble::tibble(series_id = c("a", "b", "c", "d", "e"), commodity = "Onion",
                         state = "Maharashtra", market = c("A", "B", "C", "D", "E"))
  dq <- tibble::tibble(rule = "impossible_price", commodity = "onion", state = "maharashtra",
                       market = "a", n = 4L)
  q <- mp_quality_score(dplyr::bind_rows(full, half, reps, odd), info, dq)
  expect_equal(q$series_id, c("a", "b", "c", "d", "e"))
  expect_equal(q$score, c(100, 50, 50, 75, 0))
  expect_equal(q$grade, c("A", "B", "B", "B", "C"))
  expect_equal(q$dropped_records, c(4L, 0L, 0L, 0L, 0L))
  expect_true(is.na(q$repeated_share[5]))
  # Filled weeks are not reported weeks.
  filled <- full
  filled$filled <- seq_along(week) > 26
  expect_equal(mp_quality_score(filled, info[1, ])$score, 50)
})

test_that("the forecast breakdown adds up to the forecast", {
  fc <- mp_forecast_latest(ripple_markets(), ripple_panel)
  blend <- fc[fc$model == "blend", ]
  expect_gt(nrow(blend), 0)
  parts <- blend$part_season + blend$part_normal + blend$part_momentum +
    blend$part_leader + blend$part_constant
  latest <- ripple_markets()
  latest <- latest[latest$week == max(latest$week), ]
  price <- latest$value[match(blend$series_id, latest$series_id)]
  expect_equal(parts, log(blend$forecast / price), tolerance = 1e-8)
  expect_true(all(blend$part_leader[blend$series_id == "onion_hub"] == 0))
  expect_true(all(nzchar(blend$why)))
})

test_that("the why text names the biggest parts and rounds small moves away", {
  why <- mandipulse:::why_text
  parts <- c(season = log(1.04), normal = log(0.99), momentum = 0.001, leader = log(1.02),
             constant = 0)
  txt <- why(parts, "Lasalgaon")
  expect_match(txt, "^Up ")
  expect_match(txt, "Lasalgaon", fixed = TRUE)
  expect_false(grepl("momentum", txt))
  expect_match(why(c(season = 0.001, normal = -0.002, momentum = 0, leader = 0, constant = 0), NA),
               "^About unchanged")
})

test_that("the India map draws located markets and skips other crops", {
  skip_if_not_installed("ggplot2")
  india <- tibble::tibble(commodity = "Onion", market = c("Lasalgaon", "Azadpur", "Nowhere"),
                          state = c("Maharashtra", "NCT of Delhi", "X"),
                          lat = c(20.15, 28.7, NA), lon = c(74.2, 77.2, NA),
                          pct_vs_norm = c(0.3, -0.2, 0.1), signal = c("alert", "normal", "normal"),
                          weeks_since_data = c(0L, 1L, 0L))
  p <- mp_plot_india(india, "Onion")
  expect_s3_class(p, "ggplot")
  expect_null(mp_plot_india(india, "Tomato"))
  # Markets that last reported too long ago are left off.
  india$weeks_since_data <- 9L
  expect_null(mp_plot_india(india, "Onion"))
})

test_that("a lead that holds in every window is stable, a fading one is not", {
  w <- leader_pair(n = 600)
  st <- mp_spillover_stability(w, pair_panel)
  expect_gte(NROW(attr(st, "windows")), 2)
  ab <- st[st$from == "onion_a" & st$to == "onion_b", ]
  expect_true(ab$stable)
  expect_equal(ab$share, 1)
  # Break the link after 2012: B stops following A.
  set.seed(9)
  late <- w$series_id == "onion_b" & w$week >= as.Date("2012-01-01")
  w$value[late] <- 1400 * exp(stats::rnorm(sum(late), 0, 0.06))
  st2 <- mp_spillover_stability(w, pair_panel)
  expect_false(st2$stable[st2$from == "onion_a" & st2$to == "onion_b"])
  # Relabelling keeps only stable leaders.
  sp <- mp_spillovers(leader_pair(n = 600), pair_panel)
  kept <- mp_stable_spillovers(sp, st)
  expect_equal(kept$leader, sp$leader)
  dropped <- mp_stable_spillovers(sp, st2)
  expect_true(all(dropped$leader %in% c("none", NA)))
})

test_that("rain at a hub is traced to later prices in distant markets", {
  set.seed(4)
  rain <- {
    days <- seq(as.Date("2005-01-03"), as.Date("2020-12-27"), by = 1)
    d <- tibble::tibble(series_id = "onion_a", date = days,
                        rain_mm = stats::rexp(length(days), 1 / 3))
    mp_rain_weekly(d)
  }
  a <- mp_rain_anomaly(rain, k = 4)
  w <- leader_pair(n = 650, seed = 5)
  w <- w[w$week >= as.Date("2008-01-07"), ]
  # Plant: four weeks after a wet month at A, B's price rises by 10% per doubling.
  b <- w$series_id == "onion_b"
  x <- a$anomaly[match(w$week[b] - 28, a$week)]
  w$value[b] <- w$value[b] * exp(0.14 * ifelse(is.na(x), 0, x))
  panel <- pair_panel
  tx <- mp_rain_transmission(w, rain, panel, lags = c(2, 4))
  hit <- tx[tx$market == "onion_b" & tx$lag == 4, ]
  expect_equal(nrow(hit), 1)
  expect_gt(hit$effect, 5)
  expect_lt(hit$q, 0.01)
  expect_true(all(tx$low <= tx$effect & tx$effect <= tx$high))
  expect_error(mp_rain_transmission(w, rain, panel, lags = 0), "1 week")
  expect_equal(nrow(mp_rain_transmission(w, rain[0, ], panel)), 0)
})

test_that("policy events are sourced, dated and drawn on the market chart", {
  ev <- mp_policy_events()
  expect_true(all(c("date", "commodity", "type", "description", "source") %in% names(ev)))
  expect_s3_class(ev$date, "Date")
  expect_false(anyNA(ev$date))
  expect_true(all(grepl("^https://", ev$source)))
  expect_true(all(ev$commodity %in% c("Tomato", "Onion", "Potato")))
  expect_false(any(is.na(mandipulse:::policy_label(ev$type))))
  expect_false(is.unsorted(ev$date))
  skip_if_not_installed("ggplot2")
  s <- mp_detect_shocks(synth_weekly(series_id = "onion_a", seed = 3, start = as.Date("2019-01-07"),
                                     n = 120))
  panel <- tibble::tibble(series_id = "onion_a", commodity = "Onion", role = "producer",
                          live_market = "Lasalgaon")
  p <- mp_plot_shocks(s, panel, "Onion", weeks = 120, events = ev)
  layers <- vapply(p$layers, function(l) class(l$geom)[1], "")
  expect_true("GeomVline" %in% layers)
  p0 <- mp_plot_shocks(s, panel, "Onion", weeks = 120)
  expect_false("GeomVline" %in% vapply(p0$layers, function(l) class(l$geom)[1], ""))
})
