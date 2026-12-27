panel_n <- tibble::tibble(series_id = c("onion_azadpur", "onion_lasalgaon"),
                          commodity = "Onion", live_market = c("Azadpur", "Lasalgaon"))
latest_n <- tibble::tibble(
  series_id = c("onion_azadpur", "onion_lasalgaon"), week = as.Date("2026-12-21"),
  signal = c("alert", "alert"), direction = "spike", value = c(3850, 3000),
  norm_value = c(2380, 2000), pct_vs_norm = c(0.618, 0.5), z = c(2.9, 2.4),
  confidence = c("high", "low"), weeks_since_data = 0L)
today <- as.Date("2026-12-22")
TOKEN <- "123456789:ABCDEFGHIJKLMNOPQRSTUVWXYZ_secret"

# ---- which alerts are new ---------------------------------------------------

test_that("only markets newly on alert count as new", {
  log <- tibble::tibble(series_id = c("onion_lasalgaon", "onion_azadpur"),
                        week = as.Date(c("2026-12-14", "2026-12-14")),
                        signal = c("alert", "watch"))
  new <- mp_new_alerts(latest_n, log, today = today)
  expect_equal(new$series_id, "onion_azadpur")       # Lasalgaon was already on alert
  expect_equal(nrow(mp_new_alerts(latest_n, log[0, ], today = today)), 2)  # first week
  expect_equal(nrow(mp_new_alerts(latest_n[0, ], log, today = today)), 0)
})

test_that("an alert already sent is not sent again", {
  sent <- tibble::tibble(sent_on = today, series_id = "onion_azadpur", week = as.Date("2026-12-21"))
  new <- mp_new_alerts(latest_n, tibble::tibble(), sent = sent, today = today)
  expect_equal(new$series_id, "onion_lasalgaon")
})

test_that("nothing is sent from stale data", {
  new <- mp_new_alerts(latest_n, tibble::tibble(), today = as.Date("2027-01-20"))
  expect_equal(nrow(new), 0)
  expect_match(attr(new, "held_back"), "more than 14 days old")
  expect_null(attr(mp_new_alerts(latest_n, tibble::tibble(), today = today), "held_back"))
})

test_that("alerts with missing numbers are held back", {
  bad <- latest_n
  bad$norm_value[1] <- NA
  bad$z[2] <- Inf
  expect_equal(nrow(mp_new_alerts(bad, tibble::tibble(), today = today)), 0)
})

# ---- messages ---------------------------------------------------------------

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
  expect_match(m, "not a confirmed shortage or crisis", fixed = TRUE)
  expect_match(m, "APMC &lt;Satana&gt;", fixed = TRUE)       # names from data are escaped
  expect_false(grepl("<Satana>", m, fixed = TRUE))
  expect_equal(attr(m, "series")[[1]]$series_id, "onion_azadpur")
  expect_length(mp_alert_messages(latest_n[0, ], panel_n), 0)
})

test_that("long lists are split under the length limit and every alert is tracked", {
  many <- latest_n[rep(1, 12), ]
  many$series_id <- paste0("onion_m", 1:12)
  many$z <- seq(2.3, 4.5, length.out = 12)
  m <- mp_alert_messages(many, panel_n, max_chars = 1000, max_alerts = 12)
  expect_gt(length(m), 1)
  expect_true(all(nchar(m) <= 1000))
  carried <- dplyr::bind_rows(attr(m, "series"))
  expect_setequal(carried$series_id, many$series_id)
  expect_false(anyDuplicated(carried$series_id) > 0)
})

test_that("a flood of alerts is capped and flagged as a possible data problem", {
  many <- latest_n[rep(1, 30), ]
  many$series_id <- paste0("onion_m", 1:30)
  many$z <- seq(2.3, 5, length.out = 30)
  m <- mp_alert_messages(many, panel_n, max_alerts = 10)
  all <- paste(m, collapse = "\n")
  expect_match(all, "30 new price alerts", fixed = TRUE)
  expect_match(all, "unusually many at once", fixed = TRUE)
  expect_match(all, "20 more markets went on alert", fixed = TRUE)
  carried <- dplyr::bind_rows(attr(m, "series"))
  expect_equal(nrow(carried), 10)
  expect_true("onion_m30" %in% carried$series_id)    # the furthest from normal are kept
  expect_false("onion_m1" %in% carried$series_id)
  expect_false(grepl("unusually", mp_alert_messages(latest_n, panel_n), fixed = TRUE))
})

test_that("a market missing from the panel is named by its ID", {
  x <- latest_n[1, ]
  x$series_id <- "onion_newmarket"
  expect_match(mp_alert_messages(x, panel_n), "<b>onion_newmarket</b>", fixed = TRUE)
})

# ---- sending one message -----------------------------------------------------

test_that("a message is sent, and secrets pasted with spaces still work", {
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req
    httr2::response_json(body = list(ok = TRUE, result = list(message_id = 1)))
  })
  mp_send_telegram("hello", token = paste0(" ", TOKEN, "\n"), chat_id = " -100123 ")
  expect_match(seen$url, paste0("/bot", TOKEN, "/sendMessage$"))
  expect_equal(seen$body$data$chat_id, "-100123")
  expect_equal(seen$body$data$parse_mode, "HTML")
  mp_send_telegram("plain", token = TOKEN, chat_id = "@mandipulse_alerts", parse_mode = NULL)
  expect_null(seen$body$data$parse_mode)
})

test_that("malformed secrets are caught early without showing the token", {
  e <- tryCatch(mp_send_telegram("x", token = "not a token", chat_id = "1"), error = function(e) e)
  expect_match(conditionMessage(e), "does not look like a bot token")
  expect_false(grepl("not a token", conditionMessage(e), fixed = TRUE))
  expect_error(mp_send_telegram("x", token = TOKEN, chat_id = "my group"), "must be a number")
  expect_error(mp_send_telegram("x", token = "", chat_id = ""), "TELEGRAM_BOT_TOKEN")
  expect_s3_class(e, "mp_telegram_error")
})

test_that("a setup problem stops the run after the first message, with a clear reason", {
  withr::local_envvar(TELEGRAM_BOT_TOKEN = "pasted wrong")
  res <- mp_send_alerts(c("a", "b"), chat_id = "1", sleep = function(x) NULL)
  expect_equal(res$sent, c(FALSE, FALSE))
  expect_match(res$error[1], "does not look like a bot token")
  expect_match(res$error[2], "stopped")
})

test_that("a 429 'slow down' reply is retried after the wait Telegram asks for", {
  calls <- 0
  waits <- numeric()
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1
    if (calls == 1) {
      return(httr2::response_json(status_code = 429, body = list(
        ok = FALSE, error_code = 429, description = "Too Many Requests: retry after 7",
        parameters = list(retry_after = 7))))
    }
    httr2::response_json(body = list(ok = TRUE))
  })
  expect_no_error(mp_send_telegram("x", token = TOKEN, chat_id = "1",
                                   sleep = function(x) waits <<- c(waits, x)))
  expect_equal(calls, 2)
  expect_equal(waits, 7)
})

test_that("a very long wait is capped at a minute", {
  waits <- numeric()
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(status_code = 429, body = list(ok = FALSE, description = "Too Many Requests",
                                                        parameters = list(retry_after = 3600)))
  })
  e <- tryCatch(mp_send_telegram("x", token = TOKEN, chat_id = "1", max_tries = 2,
                                 sleep = function(x) waits <<- c(waits, x)),
                mp_telegram_error = function(e) e)
  expect_equal(waits, 60)
  expect_equal(e$code, 429L)
})

test_that("Telegram server errors are retried, then reported without the token", {
  calls <- 0
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1
    httr2::response_json(status_code = 502, body = list(ok = FALSE, description = "Bad Gateway"))
  })
  withr::local_envvar(TELEGRAM_BOT_TOKEN = TOKEN, TELEGRAM_CHAT_ID = "-1")
  e <- tryCatch(mp_send_telegram("x", max_tries = 3, sleep = function(x) NULL),
                mp_telegram_error = function(e) e)
  expect_equal(calls, 3)
  expect_equal(e$code, 502L)
  shown <- paste(conditionMessage(e), paste(capture.output(print(e)), collapse = " "),
                 paste(capture.output(str(unclass(e))), collapse = " "))
  expect_match(conditionMessage(e), "Bad Gateway")
  expect_false(grepl("secret", shown, fixed = TRUE))   # not in the message, trace or fields
})

test_that("a client error such as a wrong chat is not retried", {
  calls <- 0
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1
    httr2::response_json(status_code = 400, body = list(ok = FALSE, description = "Bad Request: chat not found"))
  })
  e <- tryCatch(mp_send_telegram("x", token = TOKEN, chat_id = "1", sleep = function(x) NULL),
                mp_telegram_error = function(e) e)
  expect_equal(calls, 1)
  expect_match(conditionMessage(e), "chat not found")
})

test_that("a network failure is retried, then reported plainly", {
  calls <- 0
  httr2::local_mocked_responses(function(req) {
    calls <<- calls + 1
    stop("Could not resolve host")
  })
  e <- tryCatch(mp_send_telegram("x", token = TOKEN, chat_id = "1", max_tries = 2,
                                 sleep = function(x) NULL),
                mp_telegram_error = function(e) e)
  expect_equal(calls, 2)
  expect_s3_class(e, "mp_telegram_error")
  expect_match(conditionMessage(e), "no answer from Telegram")
})

# ---- sending several ---------------------------------------------------------

fake_sender <- function(fail = list()) {
  log <- list()
  f <- function(text, chat_id, parse_mode = "HTML") {
    n <- length(log) + 1
    log[[n]] <<- list(text = text, chat_id = chat_id, parse_mode = parse_mode)
    hit <- fail[[as.character(n)]]
    if (!is.null(hit)) {
      rlang::abort(paste("Telegram did not accept the message:", hit$description),
                   class = "mp_telegram_error", code = hit$code, description = hit$description,
                   migrate_to = hit$migrate_to)
    }
    invisible(list(ok = TRUE))
  }
  list(send = f, log = function() log)
}

test_that("messages are paced: about one a second, slower for groups", {
  waits <- numeric()
  s <- fake_sender()
  mp_send_alerts(c("a", "b", "c"), chat_id = "42", send = s$send, sleep = function(x) waits <<- c(waits, x))
  expect_equal(waits, c(1.1, 1.1))
  waits <- numeric()
  mp_send_alerts(c("a", "b"), chat_id = "-100", send = s$send, sleep = function(x) waits <<- c(waits, x))
  expect_equal(waits, 3.1)
})

test_that("HTML Telegram cannot read is sent again as plain text", {
  s <- fake_sender(list(`1` = list(code = 400L, description = "Bad Request: can't parse entities")))
  res <- mp_send_alerts("<b>Onion</b> &amp; more", chat_id = "1", send = s$send, sleep = function(x) NULL)
  expect_true(res$sent)
  second <- s$log()[[2]]
  expect_null(second$parse_mode)
  expect_equal(second$text, "Onion & more")
})

test_that("a group that moved is followed, with a warning to update the secret", {
  s <- fake_sender(list(`1` = list(code = 400L, description = "Bad Request: group chat was upgraded",
                                   migrate_to = -1009876)))
  expect_warning(
    res <- mp_send_alerts(c("a", "b"), chat_id = "-555", send = s$send, sleep = function(x) NULL),
    "moved to chat ID -1009876"
  )
  expect_true(all(res$sent))
  expect_equal(vapply(s$log(), `[[`, "", "chat_id"), c("-555", "-1009876", "-1009876"))
})

test_that("a blocked bot or bad token stops the run; other errors skip one message", {
  s <- fake_sender(list(`2` = list(code = 403L, description = "Forbidden: bot was blocked by the user")))
  res <- mp_send_alerts(c("a", "b", "c", "d"), chat_id = "1", send = s$send, sleep = function(x) NULL)
  expect_equal(res$sent, c(TRUE, FALSE, FALSE, FALSE))
  expect_match(res$error[2], "blocked")
  expect_match(res$error[3], "stopped after the error above")
  expect_length(s$log(), 2)

  s2 <- fake_sender(list(`2` = list(code = 400L, description = "Bad Request: message is too long")))
  res2 <- mp_send_alerts(c("a", "b", "c"), chat_id = "1", send = s2$send, sleep = function(x) NULL)
  expect_equal(res2$sent, c(TRUE, FALSE, TRUE))
})

test_that("only alerts that were really sent are recorded, once", {
  dir <- withr::local_tempdir()
  many <- latest_n[rep(1, 6), ]
  many$series_id <- paste0("onion_m", 1:6)
  msgs <- mp_alert_messages(many, panel_n, max_chars = 400)
  expect_gt(length(msgs), 2)
  fail_from <- 2
  s <- fake_sender(setNames(rep(list(list(code = 403L, description = "Forbidden")), 1), fail_from))
  res <- mp_send_alerts(msgs, chat_id = "1", send = s$send, sleep = function(x) NULL)
  n <- mp_record_sent(msgs, res, dir, sent_on = today)
  sent <- mp_read_sent(dir)
  expect_equal(n, nrow(attr(msgs, "series")[[1]]))
  expect_setequal(sent$series_id, attr(msgs, "series")[[1]]$series_id)

  # Next run: the alerts already sent are skipped, the rest are still new.
  again <- mp_new_alerts(many, tibble::tibble(), sent = sent, today = today)
  expect_setequal(again$series_id, setdiff(many$series_id, sent$series_id))
  # Recording the same alerts twice adds nothing.
  expect_equal(mp_record_sent(msgs, res, dir, sent_on = today), 0L)
})
