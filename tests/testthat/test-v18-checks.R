# The frozen rules, rises found by a fixed rule, stronger checks on the
# forecast gain, the two history sources, patchy data, reporting coverage
# and what an alert means.

test_that("the package defaults match the frozen rules", {
  r <- mp_frozen_rules()
  v <- stats::setNames(r$value, r$rule)
  expect_equal(mp_frozen_on(), as.Date("2026-12-27"))
  expect_s3_class(attr(r, "frozen_on"), "Date")
  f <- formals(mp_detect_shocks)
  expect_equal(f$watch, as.numeric(v[["watch_z"]]))
  expect_equal(f$alert, as.numeric(v[["alert_z"]]))
  expect_equal(f$min_pct, as.numeric(v[["min_pct"]]))
  expect_equal(f$min_weeks, as.numeric(v[["seasonal_min_weeks"]]))
  expect_equal(f$level_window, as.numeric(v[["level_window"]]))
  expect_equal(f$level_skip, as.numeric(v[["level_skip"]]))
  expect_equal(formals(mp_forecast_latest)$model, v[["forecast_model"]])
  expect_equal(eval(formals(mp_forecast_latest)$horizons), 1:4)
  expect_equal(formals(mp_backtest)$refit_every, as.numeric(v[["refit_every"]]))
  # The weekly pipeline uses the defaults: no threshold is overridden there.
  pipe <- test_path("..", "..", "pipelines", "weekly.R")
  skip_if_not(file.exists(pipe))
  code <- paste(readLines(pipe), collapse = "\n")
  expect_false(grepl("[^_]watch\\s*=|[^_]alert\\s*=|min_pct\\s*=|refit_every\\s*=", code))
})

test_that("only forecasts made after the freeze are scored as live", {
  rec <- tibble::tibble(
    logged_on = as.Date(c("2026-12-25", "2026-12-28", "2026-12-28", "2027-01-04", "2027-01-04")),
    origin = as.Date(c("2026-12-21", "2026-12-21", "2026-12-21", "2026-12-28", "2026-12-28")),
    h = c(1L, 1L, 2L, 1L, 1L), model = "blend",
    error = c(0.5, 0.10, -0.20, NA, -0.10), naive_error = c(0.5, 0.20, -0.20, NA, -0.30),
    in_range = c(FALSE, TRUE, FALSE, NA, TRUE),
    status = c("scored", "scored", "scored", "waiting", "scored")
  )
  s <- mp_since_freeze(rec, frozen_on = as.Date("2026-12-27"))
  one <- s[s$h %in% 1L, ]
  expect_equal(one$n_scored, 2)
  expect_equal(one$n_waiting, 1)
  expect_equal(one$mape, mean(c(0.10, 0.10)))
  expect_equal(one$coverage, 1)
  tot <- s[is.na(s$h), ]
  expect_equal(tot$n_scored, 3)
  expect_equal(tot$skill, 1 - sum(abs(log1p(c(0.1, -0.2, -0.1)))) / sum(abs(log1p(c(0.2, -0.2, -0.3)))))
  # Before any scored forecast, numbers are missing, not zero.
  e <- mp_since_freeze(rec[0, ], frozen_on = as.Date("2026-12-27"))
  expect_true(all(is.na(e$mape)))
  expect_true(all(e$n_scored == 0))
})

flat_weekly <- function(values, id = "onion_a", start = as.Date("2004-01-05")) {
  tibble::tibble(series_id = id, week = start + 7 * (seq_along(values) - 1), value = values,
                 filled = FALSE)
}

test_that("a fixed rule finds rises and tells spikes from recoveries", {
  set.seed(2)
  n <- 52 * 8
  v <- 1000 * exp(stats::rnorm(n, 0, 0.02))
  spike <- 52 * 6 + 10                      # a 50% rise over four weeks
  v[spike:(spike + 5)] <- v[spike:(spike + 5)] * 1.5
  dip <- 52 * 7 + 10                        # a fall to half, then back to normal
  v[(dip - 8):(dip - 1)] <- v[(dip - 8):(dip - 1)] * 0.5
  w <- flat_weekly(v)
  ev <- mp_objective_events(w, since = "2005-01-01")
  expect_equal(nrow(ev), 2)
  expect_equal(ev$start[1], w$week[spike])
  expect_true(ev$spike[1])
  expect_gt(ev$vs_usual[1], 0.3)
  expect_false(ev$spike[2])               # the recovery ends near normal
  # Rises inside `gap` weeks belong to the first; filled weeks are ignored.
  w2 <- w
  w2$value[spike + 7] <- w2$value[spike + 7] * 1.5
  expect_equal(nrow(mp_objective_events(w2, since = "2005-01-01")), 2)
  w3 <- w
  w3$filled[spike] <- TRUE
  w3$filled[(spike + 1):(spike + 5)] <- TRUE
  expect_equal(nrow(mp_objective_events(w3, since = "2005-01-01")), 1)
  expect_equal(nrow(mp_objective_events(w[0, ])), 0)
})

test_that("the fixed-rule check scores alerts near each rise, by period", {
  weeks <- seq(as.Date("2015-01-05"), as.Date("2027-03-01"), by = 7)
  shocks <- tibble::tibble(series_id = "onion_a", week = weeks, status = "ok", z = 0,
                           signal = "normal", direction = NA_character_)
  ev <- tibble::tibble(series_id = "onion_a",
                       start = as.Date(c("2016-03-07", "2020-06-01", "2023-08-07", "2027-01-11")),
                       rise = 0.4, vs_usual = 0.5, spike = TRUE)
  hit <- function(d, sig) {
    i <- which(shocks$week == d)
    shocks$signal[i] <<- sig
    shocks$direction[i] <<- "spike"
    shocks$z[i] <<- 3
  }
  hit(as.Date("2016-03-14"), "alert")      # caught one week after the start
  hit(as.Date("2020-05-18"), "watch")      # watch only, two weeks before
  hit(as.Date("2018-01-01"), "alert")      # an alarm with no rise near it
  panel <- tibble::tibble(series_id = "onion_a", commodity = "Onion")
  known <- tibble::tibble(commodity = "Onion", from = as.Date("2023-08-01"),
                          to = as.Date("2023-10-31"), note = "known")
  chk <- mp_objective_check(ev, shocks, panel, known = known, frozen_on = as.Date("2026-12-27"))
  e <- chk$events
  expect_equal(e$caught_alert, c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(e$caught_watch, c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(e$weeks_to_alert[1], 1)
  expect_equal(e$known_crisis, c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(e$period, c("2008-2018", "2019 to freeze", "2019 to freeze", "after freeze"))
  s <- chk$summary
  row <- s[s$definition == "spikes" & s$set == "all" & s$period == "all periods" & s$level == "alert", ]
  expect_equal(row$events, 4)
  expect_equal(row$caught, 1 / 4)
  expect_equal(row$alarm_episodes, 2)
  expect_equal(row$alarm_share, 1 / 2)
  out <- s[s$definition == "spikes" & s$set == "outside known crises" & s$period == "all periods" &
             s$level == "watch", ]
  expect_equal(out$events, 3)
  expect_equal(out$caught, 2 / 3)
  after <- s[s$period == "after freeze" & s$definition == "spikes" & s$set == "all" & s$level == "alert", ]
  expect_equal(after$events, 1)
})

fake_bt <- function(gain = 0.3, weeks = 150, markets = 4, seed = 1) {
  set.seed(seed)
  origin <- seq(as.Date("2019-01-07"), by = 7, length.out = weeks)
  g <- expand.grid(series_id = paste0("potato_", letters[seq_len(markets)]), origin = origin,
                   h = 1:2, stringsAsFactors = FALSE)
  g$actual <- 7 + stats::rnorm(nrow(g), 0, 0.1)
  naive <- g
  naive$model <- "naive"
  naive$pred <- g$actual + stats::rnorm(nrow(g), 0, 0.1)
  blend <- g
  blend$model <- "blend"
  blend$pred <- g$actual + stats::rnorm(nrow(g), 0, 0.1 * (1 - gain))
  out <- tibble::as_tibble(rbind(naive, blend))
  out$lo <- out$pred - 0.13
  out$hi <- out$pred + 0.13
  out
}

test_that("the gain check gives a range, a small-sample test and years", {
  bt <- fake_bt()
  panel <- tibble::tibble(series_id = paste0("potato_", letters[1:4]), commodity = "Potato")
  g <- mp_gain_check(bt, panel, reps = 300)
  all1 <- g[g$group_type == "all" & g$h == 1, ]
  expect_gt(all1$skill, 0.15)
  expect_lt(all1$low, all1$skill)
  expect_gt(all1$high, all1$skill)
  expect_lt(all1$dm_p, 0.001)
  expect_gte(all1$dm_p_hln, all1$dm_p)
  expect_setequal(unique(g$group[g$group_type == "year"]), c("2019", "2020", "2021"))
  # No real gain: the range covers zero.
  flat <- mp_gain_check(fake_bt(gain = 0, seed = 4), panel, reps = 300)
  f1 <- flat[flat$group_type == "all" & flat$h == 1, ]
  expect_lt(f1$low, 0)
  expect_gt(f1$high, 0)
  # The same seed gives the same ranges.
  expect_equal(mp_gain_check(bt, panel, reps = 300)$low, g$low)
  expect_equal(nrow(mp_gain_check(bt[0, ], panel)), 0)
})

test_that("the small-sample correction matters most with few weeks", {
  set.seed(5)
  d <- stats::rnorm(20, 0.3, 1)
  o <- seq(as.Date("2020-01-06"), by = 7, length.out = 20)
  p <- mandipulse:::dm_test(d, o, 2)
  p_hln <- mandipulse:::dm_test(d, o, 2, hln = TRUE)
  expect_gt(p_hln, p)
  big <- stats::rnorm(2000, 0.3, 1)
  ob <- seq(as.Date("1980-01-07"), by = 7, length.out = 2000)
  expect_equal(mandipulse:::dm_test(big, ob, 1, hln = TRUE), mandipulse:::dm_test(big, ob, 1),
               tolerance = 0.05)
})

test_that("accuracy is split by how many recent weeks had a real price", {
  bt <- fake_bt(weeks = 30)
  bt <- bt[bt$h == 1, ]
  weeks <- seq(as.Date("2018-06-04"), as.Date("2019-08-05"), by = 7)
  w <- tibble::as_tibble(expand.grid(series_id = paste0("potato_", letters[1:4]), week = weeks,
                                     stringsAsFactors = FALSE))
  w$value <- 1000
  w$filled <- FALSE
  # Market d had six gap-filled weeks in early 2019.
  w$filled[w$series_id == "potato_d" & w$week >= as.Date("2019-01-07") &
             w$week <= as.Date("2019-02-11")] <- TRUE
  a <- mp_accuracy_by_reporting(bt, w)
  expect_setequal(a$reported, c("all 13", "6-8", "9-12"))
  expect_equal(sum(a$n), nrow(bt[bt$model == "blend", ]))
  expect_true(all(a$coverage >= 0 & a$coverage <= 1))
  expect_equal(a$reported[1], "all 13")
})

test_that("CEDA and data.gov.in are compared on weeks both have", {
  panel <- tibble::tibble(series_id = "onion_a", commodity = "Onion", state = "Maharashtra",
                          live_state = "Maharashtra", market_id = "1", live_market = "Lasalgaon",
                          live_aliases = "")
  days <- seq(as.Date("2024-01-01"), as.Date("2024-06-30"), by = 1)
  hist <- tibble::tibble(series_id = "onion_a", date = days, modal_price = 1000)
  live <- tibble::tibble(commodity = "Onion", state = "Maharashtra", market = "Lasalgaon",
                         arrival_date = days, modal_price = 1000)
  live$modal_price[live$arrival_date >= as.Date("2024-03-04") &
                     live$arrival_date <= as.Date("2024-03-10")] <- 1080
  s <- mp_source_check(panel, hist, live)
  a <- s[s$series_id == "onion_a", ]
  expect_equal(a$weeks, 26)
  expect_equal(a$median_gap, 0)
  expect_equal(a$within_5, 25 / 26)
  expect_equal(a$within_10, 1)
  expect_equal(s$series_id[nrow(s)], "All")
  expect_equal(nrow(mp_source_check(panel, hist[0, ], live)), 0)
})

test_that("reporting coverage counts fresh prices against the usual", {
  weeks <- seq(as.Date("2025-01-06"), as.Date("2026-03-02"), by = 7)
  ids <- paste0("m", 1:10)
  w <- tibble::as_tibble(expand.grid(series_id = ids, week = weeks, stringsAsFactors = FALSE))
  w$value <- 1000
  w$filled <- FALSE
  w$repeated <- FALSE
  # In the last four weeks, four markets go quiet and one only repeats.
  last4 <- w$week > max(weeks) - 28
  w <- w[!(last4 & w$series_id %in% c("m7", "m8", "m9", "m10")), ]
  w$repeated[w$series_id == "m6" & w$week > max(weeks) - 28] <- TRUE
  info <- tibble::tibble(series_id = ids, commodity = "Onion",
                         state = rep(c("Maharashtra", "Karnataka"), each = 5))
  r <- mp_reporting_coverage(w, info)
  ai <- r[r$state == "All India", ]
  expect_equal(ai$markets_recent, 5L)
  expect_equal(ai$markets_usual, 10)
  expect_equal(ai$share, 0.5)
  expect_equal(r$markets_recent[r$state == "Maharashtra"], 5L)
  expect_equal(r$markets_recent[r$state == "Karnataka"], 0L)
  expect_equal(r$last_report[r$state == "Karnataka"], max(weeks) - 28)
  expect_equal(r$last_report[r$state == "All India"], max(weeks))
  expect_equal(nrow(mp_reporting_coverage(w[0, ], info)), 0)
})

test_that("every place that shows alerts says what an alert means", {
  m <- mp_alert_meaning()
  expect_match(m, "not a confirmed shortage", fixed = TRUE)
  ui <- paste(as.character(mp_app_ui()), collapse = "")
  expect_match(ui, "not a confirmed shortage", fixed = TRUE)
})
