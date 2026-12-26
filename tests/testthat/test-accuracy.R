# Range calibration and the forecast record.

test_that("calibration counts hits and misses, in crisis and ordinary weeks", {
  panel <- tibble::tibble(series_id = c("onion_x", "tomato_y"), commodity = c("Onion", "Tomato"))
  origins <- seq(as.Date("2019-01-07"), by = 7, length.out = 10)
  bt <- tibble::tibble(series_id = rep(c("onion_x", "tomato_y"), each = 10), origin = rep(origins, 2),
                       h = 1L, model = "blend", pred = log(100), lo = log(90), hi = log(110),
                       actual = log(c(100, 100, 100, 100, 100, 100, 100, 100, 80, 130,
                                      100, 100, 100, 100, 100, 100, 100, 100, 100, 100)))
  ev <- tibble::tibble(commodity = "Onion", from = as.Date("2019-03-01"), to = as.Date("2019-03-31"))
  cal <- mp_calibration(bt, panel, events = ev)
  on_all <- cal[cal$commodity == "Onion" & cal$weeks == "All", ]
  expect_equal(on_all$n, 10)
  expect_equal(c(on_all$coverage, on_all$below, on_all$above), c(0.8, 0.1, 0.1))
  # Targets 7 days after origins: the last three onion targets fall in March
  # (4, 11 and 18 March), and only the first of them was inside the range.
  crisis <- cal[cal$commodity == "Onion" & cal$weeks == "Crisis", ]
  expect_equal(crisis$n, 3)
  expect_equal(crisis$coverage, 1 / 3)
  expect_equal(cal$coverage[cal$commodity == "Tomato" & cal$weeks == "All"], 1)
  expect_false(any(cal$commodity == "Tomato" & cal$weeks == "Crisis"))
  expect_equal(cal$n[cal$commodity == "All" & cal$weeks == "All"], 20)
  expect_equal(on_all$mape, mean(abs(c(rep(0, 8), 100 / 80 - 1, 100 / 130 - 1))))
  expect_equal(nrow(mp_calibration(bt[0, ], panel, events = ev)), 0)
})

test_that("the forecast record scores, waits and notes missing prices", {
  log <- list(forecasts = tibble::tibble(
    logged_on = as.Date("2026-12-07"), series_id = "a", origin = as.Date("2026-12-07"),
    h = 1:3, target_week = as.Date(c("2026-12-14", "2026-12-21", "2026-12-28")),
    model = "blend", forecast = c(110, 120, 130), lo = c(100, 100, 100), hi = c(120, 115, 140)))
  weekly <- tibble::tibble(series_id = "a",
                           week = as.Date(c("2026-12-07", "2026-12-14", "2026-12-21")),
                           value = c(100, 100, NA), filled = c(FALSE, FALSE, TRUE))
  r <- mp_forecast_record(log, weekly)
  r <- r[order(r$h), ]
  expect_equal(r$status, c("scored", "no price", "waiting"))
  expect_equal(r$error[1], 0.1)
  expect_equal(r$naive_error[1], 0)
  expect_true(r$in_range[1])
  expect_true(all(is.na(r$actual[2:3])))
  s <- mp_score_log(log, weekly)
  expect_equal(s$scored, c(1L, 0L, 0L))
  expect_equal(s$mape[1], 0.1)
  expect_equal(nrow(mp_forecast_record(list(forecasts = tibble::tibble()), weekly)), 0)
})
