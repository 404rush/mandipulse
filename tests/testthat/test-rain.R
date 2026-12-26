# Rainfall at the producing hubs: parsing, weekly totals, anomalies and
# the forecast experiment.

fake_rain <- function(hubs = c("onion_lasalgaon", "onion_pimpalgaon"), start = "2001-01-01",
                      end = "2024-12-31", seed = 1) {
  set.seed(seed)
  days <- seq(as.Date(start), as.Date(end), by = 1)
  dplyr::bind_rows(lapply(hubs, function(h) {
    monsoon <- as.integer(format(days, "%m")) %in% 6:9
    tibble::tibble(series_id = h, date = days,
                   rain_mm = ifelse(monsoon, stats::rexp(length(days), 1 / 8), stats::rexp(length(days), 2)))
  }))
}

test_that("NASA POWER responses are parsed, with -999 as missing", {
  json <- paste(readLines(test_path("fixtures", "power_rain.json")), collapse = "")
  d <- mandipulse:::parse_power(json)
  expect_equal(d$date, as.Date(c("2026-01-05", "2026-01-06", "2026-01-07", "2026-01-08")))
  expect_equal(d$rain_mm, c(0, 2.5, NA, 12.1))
  expect_equal(d$tmax_c, c(31.2, 30.4, NA, 41.0))
  # An older response with rain only still parses, with no daily highs.
  old <- '{"properties":{"parameter":{"PRECTOTCORR":{"20260105":1.0}}}}'
  expect_true(is.na(mandipulse:::parse_power(old)$tmax_c))
  expect_error(mandipulse:::parse_power('{"properties":{"parameter":{}}}'), "no PRECTOTCORR")
})

test_that("the request asks for rainfall at the right point and dates", {
  seen <- NULL
  local_mocked_bindings(
    req_perform = function(req, ...) {
      seen <<- req$url
      httr2::response(200, body = charToRaw(paste(readLines(test_path("fixtures", "power_rain.json")),
                                                  collapse = "")))
    },
    .package = "httr2"
  )
  d <- mp_power_rain(20.15, 74.233, "2026-01-05", "2026-01-08")
  expect_match(seen, "PRECTOTCORR", fixed = TRUE)
  expect_match(seen, "T2M_MAX", fixed = TRUE)
  expect_match(seen, "start=20260105", fixed = TRUE)
  expect_match(seen, "end=20260108", fixed = TRUE)
  expect_match(seen, "latitude=20.15", fixed = TRUE)
  expect_equal(nrow(d), 4)
})

test_that("every hub is fetched and labelled", {
  pts <- mp_rain_points()
  expect_setequal(pts$series_id, c("onion_lasalgaon", "onion_pimpalgaon", "tomato_kolar",
                                   "tomato_madanapalli", "tomato_pune", "potato_agra",
                                   "potato_farukhabad", "potato_burdwan"))
  expect_true(all(pts$series_id %in% mp_load_panel()$series_id))
  calls <- 0
  d <- mp_fetch_rain(pts[1:2, ], "2026-01-01", "2026-01-02", fetch = function(lat, lon, s, e) {
    calls <<- calls + 1
    tibble::tibble(date = as.Date(c("2026-01-01", "2026-01-02")), rain_mm = c(1, lat))
  })
  expect_equal(calls, 2)
  expect_equal(d$series_id, rep(pts$series_id[1:2], each = 2))
})

test_that("weekly totals start on Monday and need a full week", {
  daily <- tibble::tibble(series_id = "a", date = seq(as.Date("2026-01-05"), by = 1, length.out = 10),
                          rain_mm = 1)
  w <- mp_rain_weekly(daily)
  expect_equal(w$week, as.Date(c("2026-01-05", "2026-01-12")))
  expect_equal(w$rain_mm, c(7, NA))
  expect_equal(w$days, c(7L, 3L))
  expect_true(all(is.na(w$tmax_c)))
  daily$tmax_c <- c(38, 39, 40, 41, 42, 30, 30, 50, 50, 50)
  w <- mp_rain_weekly(daily)
  expect_equal(w$tmax_c, c(mean(c(38, 39, 40, 41, 42, 30, 30)), NA))
  expect_equal(w$hot_days[1], 3L)
})

test_that("heat anomalies compare with earlier years and flag hot spells", {
  d <- fake_rain(hubs = "onion_lasalgaon", start = "2001-01-01", end = "2024-12-31")
  set.seed(3)
  d$tmax_c <- 32 + 6 * sin(2 * pi * as.integer(format(d$date, "%j")) / 365) + stats::rnorm(nrow(d), 0, 1)
  hot <- d$date >= as.Date("2024-05-01") & d$date <= as.Date("2024-05-31")
  d$tmax_c[hot] <- d$tmax_c[hot] + 6
  w <- mp_rain_weekly(d)
  h <- mp_heat_anomaly(w, k = 4, base_years = 2001:2020)
  expect_true(all(is.na(h$normal_k[h$week < as.Date("2005-01-01")])))
  may <- h[h$week == as.Date("2024-05-27"), ]
  expect_equal(may$flag, "hot")
  expect_gt(may$anomaly, 4)
  expect_lt(abs(stats::median(h$anomaly[format(h$week, "%Y") == "2015"], na.rm = TRUE)), 1)
  # Changing a later year leaves earlier anomalies alone.
  w2 <- w
  late <- w2$week >= as.Date("2016-01-01")
  w2$tmax_c[late] <- w2$tmax_c[late] + 10
  h2 <- mp_heat_anomaly(w2, k = 4, base_years = 2001:2020)
  early <- h$week < as.Date("2016-01-01")
  expect_equal(h$anomaly[early], h2$anomaly[early])
  # No temperature, no rows.
  w$tmax_c <- NA_real_
  expect_equal(nrow(mp_heat_anomaly(w)), 0)
  # The watch carries the heat columns.
  r <- mp_rain_watch(mp_rain_weekly(d))
  expect_true(all(c("tmax_4w", "heat_anomaly", "hot_days_4w", "heat_flag") %in% names(r)))
})

test_that("anomalies use only earlier base years and flag heavy rain", {
  w <- mp_rain_weekly(fake_rain(hubs = "onion_lasalgaon"))
  a <- mp_rain_anomaly(w, k = 4, base_years = 2001:2020)
  expect_true(all(is.na(a$normal_k[a$week < as.Date("2004-01-01")])))   # needs 5 earlier years
  expect_true(all(!is.na(a$normal_k[a$week >= as.Date("2010-01-01") & !is.na(a$rain_k)])))
  # Changing a later year leaves earlier anomalies alone.
  w2 <- w
  late <- w2$week >= as.Date("2015-01-01")
  w2$rain_mm[late] <- w2$rain_mm[late] * 5
  a2 <- mp_rain_anomaly(w2, k = 4, base_years = 2001:2020)
  early <- a$week < as.Date("2015-01-01")
  expect_equal(a$anomaly[early], a2$anomaly[early])
  # A very wet month is flagged heavy.
  wet <- w
  wet$rain_mm[wet$week >= as.Date("2024-07-01") & wet$week <= as.Date("2024-07-22")] <- 900
  aw <- mp_rain_anomaly(wet, k = 4, base_years = 2001:2020)
  expect_equal(aw$flag[aw$week == as.Date("2024-07-22")], "heavy")
})

test_that("the watch gives the latest four weeks at each hub", {
  w <- mp_rain_weekly(fake_rain())
  r <- mp_rain_watch(w)
  expect_equal(nrow(r), 2)
  expect_equal(r$place, c("Lasalgaon", "Pimpalgaon Baswant"))
  expect_true(all(r$week == max(w$week[!is.na(w$rain_mm)])))
  expect_equal(nrow(mp_rain_watch(mp_read_rain(withr::local_tempdir()))), 0)
})

test_that("the experiment finds a planted rain effect and none in noise", {
  panel <- tibble::tibble(series_id = c("onion_lasalgaon", "onion_azadpur"),
                          commodity = "Onion", role = c("producer", "consumer"))
  w <- mp_rain_weekly(fake_rain(hubs = "onion_lasalgaon"))
  feats <- mandipulse:::rain_features(w, panel)
  feats <- feats[feats$origin >= as.Date("2007-01-01") & !is.na(feats$a4) & !is.na(feats$a12), ]
  set.seed(2)
  bt <- dplyr::bind_rows(lapply(1:2, function(h) {
    f <- feats
    f$h <- h; f$model <- "blend"
    f$actual <- log(2000) + stats::rnorm(nrow(f), 0, 0.1)
    f$pred_noise <- f$actual + stats::rnorm(nrow(f), 0, 0.1)
    f$pred <- f$actual - 0.3 * f$a4 + stats::rnorm(nrow(f), 0, 0.05)   # misses the rain effect
    f[c("series_id", "origin", "h", "model", "actual", "pred", "pred_noise")]
  }))
  r <- mp_rain_experiment(bt, w, panel, train_end = "2015-12-31", test_start = "2016-01-01")
  expect_equal(nrow(r), 2)
  expect_true(all(r$skill > 0.2))
  expect_true(all(r$dm_p < 0.01))
  expect_true(all(is.na(r$coef_heat)))   # no temperature in these data
  bt$pred <- bt$pred_noise
  r0 <- mp_rain_experiment(bt, w, panel, train_end = "2015-12-31", test_start = "2016-01-01")
  expect_true(all(abs(r0$skill) < 0.05))
  expect_equal(nrow(mp_rain_experiment(bt, w[0, ], panel)), 0)
})
