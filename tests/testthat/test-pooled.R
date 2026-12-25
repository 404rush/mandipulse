# Pooled seasonal patterns for markets with short histories.

pooled_markets <- function() {
  long <- lapply(1:4, function(i) synth_weekly(n = 260, series_id = paste0("long", i), seed = i,
                                               start = as.Date("2021-01-04")))
  short <- synth_weekly(n = 260, series_id = "short", seed = 9, start = as.Date("2021-01-04"))
  short <- tail(short, 70)
  weekly <- dplyr::bind_rows(c(long, list(short)))
  info <- data.frame(series_id = c(paste0("long", 1:4), "short"),
                     commodity = "Onion", state = c("A", "A", "A", "B", "A"))
  list(weekly = weekly, info = info)
}

test_that("short markets borrow the pattern of long markets in their state", {
  m <- pooled_markets()
  p <- mp_pooled_profiles(m$weekly, m$info, min_weeks = 156)
  expect_setequal(names(p), m$info$series_id)
  expect_length(p$short, 52)
  expect_equal(attr(p$short, "pooled_from"), "state")
  expect_equal(attr(p$short, "n_series"), 3)
  expect_true(is.finite(attr(p$short, "sigma")))
  expect_equal(mean(p$short), 0, tolerance = 1e-12)
  # The synthetic cycle peaks around week 13 and bottoms around week 39.
  expect_gt(p$short[13], p$short[39])
})

test_that("a state with too few long markets falls back to the national pattern", {
  m <- pooled_markets()
  m$info$state[m$info$series_id == "short"] <- "C"
  p <- mp_pooled_profiles(m$weekly, m$info, min_weeks = 156)
  expect_equal(attr(p$short, "pooled_from"), "national")
  expect_equal(attr(p$short, "n_series"), 4)
})

test_that("the detector uses a pooled pattern only where its own is missing", {
  m <- pooled_markets()
  p <- mp_pooled_profiles(m$weekly, m$info, min_weeks = 156)
  plain <- mp_detect_shocks(m$weekly, min_weeks = 156)
  with_pool <- mp_detect_shocks(m$weekly, min_weeks = 156, profiles = p)
  long <- with_pool$series_id != "short"
  expect_equal(with_pool$z[long], plain$z[long])
  expect_true(all(with_pool$norm_source[long & !is.na(with_pool$z)] == "own"))
  short <- with_pool[with_pool$series_id == "short", ]
  expect_true(all(is.na(plain$z[plain$series_id == "short"])))
  expect_true(any(!is.na(short$z)))
  expect_true(all(short$norm_source[!is.na(short$z)] == "pooled"))
  expect_true(all(short$confidence[!is.na(short$z)] == "low"))
})

test_that("a pooled spread is never narrower than its source markets'", {
  m <- pooled_markets()
  p <- mp_pooled_profiles(m$weekly, m$info, min_weeks = 156)
  attr(p$short, "sigma") <- 5
  s <- mp_detect_shocks(m$weekly[m$weekly$series_id == "short", ], min_weeks = 156, profiles = p)
  expect_true(all(s$sigma[!is.na(s$sigma)] >= 5))
})

test_that("pooled patterns are not used in real-time mode", {
  m <- pooled_markets()
  p <- mp_pooled_profiles(m$weekly, m$info, min_weeks = 156)
  short <- m$weekly[m$weekly$series_id == "short", ]
  expect_warning(s <- mp_detect_shocks(short, realtime = TRUE, profiles = p), "ignored")
  expect_true(all(is.na(s$z)))
})

test_that("pooled-norm markets stay out of the Telegram alert", {
  panel <- tibble::tibble(series_id = "onion_azadpur", commodity = "Onion", live_market = "Azadpur")
  new <- tibble::tibble(series_id = "onion_azadpur", week = as.Date("2026-12-21"), signal = "alert",
                        direction = "spike", value = 3850, norm_value = 2380, pct_vs_norm = 0.618,
                        z = 2.9, confidence = "high", weeks_since_data = 0L)
  india <- tibble::tibble(market = c("A APMC", "B APMC"), state = "X", commodity = "Onion",
                          status = "ok", signal = "alert", weeks_since_data = 0L, z = c(3, 4),
                          pct_vs_norm = c(0.5, 0.9), norm_source = c("own", "pooled"))
  m <- mp_alert_messages(new, panel, india = india)
  expect_match(m, "1 onion markets on alert", fixed = TRUE)
})
