panel_n <- tibble::tibble(series_id = c("onion_azadpur", "onion_lasalgaon"),
                          commodity = "Onion", live_market = c("Azadpur", "Lasalgaon"))
latest_n <- tibble::tibble(
  series_id = c("onion_azadpur", "onion_lasalgaon"), week = as.Date("2026-12-21"),
  signal = c("alert", "alert"), direction = "spike", value = c(3850, 3000),
  norm_value = c(2380, 2000), pct_vs_norm = c(0.618, 0.5), z = c(2.9, 2.4),
  confidence = c("high", "low"), weeks_since_data = 0L)

test_that("only markets newly on alert count as new", {
  log <- tibble::tibble(series_id = c("onion_lasalgaon", "onion_azadpur"),
                        week = as.Date(c("2026-12-14", "2026-12-14")),
                        signal = c("alert", "watch"))
  new <- mp_new_alerts(latest_n, log)
  expect_equal(new$series_id, "onion_azadpur")       # Lasalgaon was already on alert
  expect_equal(nrow(mp_new_alerts(latest_n, log[0, ])), 2)  # first week: all new
  expect_equal(nrow(mp_new_alerts(latest_n[0, ], log)), 0)
})

test_that("messages say which market, how far, why and the track record", {
  arrivals <- tibble::tibble(series_id = "onion_azadpur", weeks_since_data = 0L,
                             pct_vs_norm = -0.3, signal = "watch")
  ripple <- tibble::tibble(follower = "onion_azadpur", source = "onion_lasalgaon",
                           lag_weeks = 2, source_pct_vs_norm = 0.5)
  record <- tibble::tibble(commodity = "Onion", direction = "spike", alerts = 41L, held = 0.73,
                           median_change = 0.05)
  india <- tibble::tibble(market = c("APMC <Satana>", "Kolar APMC"), state = c("Maharashtra", "Karnataka"),
                          commodity = c("Onion", "Tomato"), status = "ok", signal = "alert",
                          weeks_since_data = 0L, z = c(3, -2.5), pct_vs_norm = c(0.4, -0.45))
  m <- mp_alert_messages(latest_n[1, ], panel_n, arrivals, ripple, record, india)
  expect_length(m, 1)
  expect_match(m, "1 new price alert</b>", fixed = TRUE)
  expect_match(m, "<b>Onion, Azadpur</b>: price alert, far above normal", fixed = TRUE)
  expect_match(m, "Rs 38.50/kg in the week of 21 Dec, 62% above normal (Rs 23.80/kg)", fixed = TRUE)
  expect_match(m, "z = 2.9, high confidence", fixed = TRUE)
  expect_match(m, "arrivals are 30% below normal", fixed = TRUE)
  expect_match(m, "Onion, Lasalgaon, which usually moves about 2 weeks before this market, is 50% above",
               fixed = TRUE)
  expect_match(m, "of 41 past onion spike alerts, 73% were still above normal", fixed = TRUE)
  expect_match(m, "1 onion, 1 tomato markets on alert", fixed = TRUE)
  expect_match(m, "APMC &lt;Satana&gt;", fixed = TRUE)       # names from data are escaped
  expect_false(grepl("<Satana>", m, fixed = TRUE))
  expect_length(mp_alert_messages(latest_n[0, ], panel_n), 0)
})

test_that("long lists are split under Telegram's length limit", {
  many <- latest_n[rep(1, 40), ]
  m <- mp_alert_messages(many, panel_n, max_chars = 1000)
  expect_gt(length(m), 1)
  expect_true(all(nchar(m) <= 1000))
  expect_match(m[1], "40 new price alerts", fixed = TRUE)
})

test_that("messages are sent to Telegram without exposing the token", {
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req
    httr2::response_json(body = list(ok = TRUE, result = list(message_id = 1)))
  })
  mp_send_telegram("hello", token = "123:SECRET", chat_id = "-100")
  expect_match(seen$url, "/bot123:SECRET/sendMessage$")
  expect_equal(seen$body$data$chat_id, "-100")
  expect_equal(seen$body$data$parse_mode, "HTML")

  httr2::local_mocked_responses(function(req) {
    httr2::response_json(status_code = 400, body = list(ok = FALSE, description = "chat not found"))
  })
  withr::local_envvar(TELEGRAM_BOT_TOKEN = "123:SECRET", TELEGRAM_CHAT_ID = "-1")
  e <- tryCatch(mp_send_telegram("x"), error = function(e) e)
  shown <- paste(conditionMessage(e), paste(capture.output(print(e)), collapse = " "),
                 paste(capture.output(str(unclass(e))), collapse = " "))
  expect_match(conditionMessage(e), "chat not found")
  expect_false(grepl("SECRET", shown, fixed = TRUE))    # not in the message, trace or fields
  expect_error(mp_send_telegram("x", token = "", chat_id = ""), "TELEGRAM_BOT_TOKEN")
})
