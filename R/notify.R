#' Markets that went on alert this week
#'
#' A market is new on alert if it is on alert in its latest week and was not
#' on alert the week before, according to the permanent log
#' ([mp_log_week()]). On the very first logged week every alert is new.
#'
#' Some alerts are held back, so a message never says something the data
#' cannot back up:
#'
#' * Rows with a missing price, norm or z-score.
#' * Alerts already sent (listed in `sent`), so a rerun of the weekly job
#'   does not send the same alert twice.
#' * Everything, if the newest data week is more than `max_age_days` old:
#'   then the data pipeline has stopped, and an old alert is not news.
#'   The reason is in `attr(result, "held_back")`.
#'
#' @param latest Output of [mp_latest_status()] for prices.
#' @param log_alerts The `alerts` element of [mp_read_log()].
#' @param sent Alerts already sent ([mp_read_sent()]), or `NULL`.
#' @param today Today's date.
#' @param max_age_days Oldest data week that still counts as current.
#' @return The rows of `latest` that are new alerts.
#' @export
mp_new_alerts <- function(latest, log_alerts, sent = NULL,
                          today = as.Date(format(Sys.time(), tz = "Asia/Kolkata")),
                          max_age_days = 14) {
  cur <- latest[latest$signal %in% "alert" & latest$weeks_since_data %in% 0, ]
  complete <- is.finite(cur$value) & is.finite(cur$norm_value) & cur$norm_value > 0 &
    is.finite(cur$z) & is.finite(cur$pct_vs_norm)
  cur <- cur[complete, ]
  if (nrow(cur) == 0) return(cur)
  newest <- max(as.Date(cur$week))
  if (newest < as.Date(today) - max_age_days) {
    out <- cur[0, ]
    attr(out, "held_back") <- sprintf(
      "The newest data week (%s) is more than %d days old, so the data pipeline may have stopped. No alerts sent.",
      format(newest), max_age_days)
    return(out)
  }
  if (!is.null(sent) && nrow(sent) > 0) {
    cur <- cur[!paste(cur$series_id, cur$week) %in% paste(sent$series_id, sent$week), ]
  }
  if (nrow(cur) == 0 || nrow(log_alerts) == 0) return(cur)
  before <- log_alerts[log_alerts$week < max(cur$week), ]
  if (nrow(before) == 0) return(cur)
  was <- paste(before$series_id, before$week)[before$signal == "alert"]
  cur[!paste(cur$series_id, cur$week - 7) %in% was, ]
}

#' Write alert messages
#'
#' One short message per new alert: which market, how far from normal, how
#' confident, why (arrivals and leading markets, where the data shows it)
#' and how often past alerts like it held ([mp_alert_record()]). A line on
#' the rest of India follows. Text is HTML for Telegram, and every name
#' from the data is escaped.
#'
#' Guards against a bad week:
#'
#' * At most `max_alerts` alerts are written out, the furthest from normal
#'   first; the rest are counted in one line.
#' * If more than half the panel goes on alert at once, the message starts
#'   with a warning: a data problem can look like a nationwide crisis.
#' * Messages are packed under `max_chars` (Telegram allows 4,096), and an
#'   alert too long for one message keeps only its first two lines.
#'
#' @param new Output of [mp_new_alerts()].
#' @param arrivals Output of [mp_latest_status()] for arrivals (optional).
#' @param ripple Ripple watch table (optional).
#' @param record Output of [mp_alert_record()] (optional).
#' @param india Output of [mp_india_latest()] (optional).
#' @param panel Output of [mp_load_panel()].
#' @param links Named character vector of links for the footer.
#' @param max_chars Longest message.
#' @param max_alerts Most alerts to write out in full.
#' @return A character vector of messages (empty if there is nothing new).
#'   `attr(, "series")` lists, for each message, the alerts it carries, as
#'   `series_id` and `week`, so only alerts that were really sent are
#'   recorded ([mp_record_sent()]).
#' @export
mp_alert_messages <- function(new, panel, arrivals = NULL, ripple = NULL, record = NULL,
                              india = NULL,
                              links = c(Dashboard = "https://404rush.shinyapps.io/mandipulse/",
                                        Bulletin = "https://404rush.github.io/mandipulse/"),
                              max_chars = 3500, max_alerts = 10) {
  if (nrow(new) == 0) return(character())
  new <- new[order(-abs(new$z)), ]
  extra <- max(0L, nrow(new) - max_alerts)
  shown <- utils::head(new, max_alerts)
  name <- function(id) {
    p <- panel[match(id, panel$series_id), ]
    ifelse(is.na(p$commodity), id, paste0(p$commodity, ", ", p$live_market))
  }
  kg <- function(x) sprintf("Rs %.2f/kg", x / 100)
  blocks <- vapply(seq_len(nrow(shown)), function(i) {
    a <- shown[i, ]
    up <- a$z > 0
    lines <- c(
      sprintf("<b>%s</b>: price alert, %s", esc(name(a$series_id)),
              if (up) "far above normal" else "far below normal"),
      sprintf("%s in the week of %s, %s %s normal (%s). z = %.1f, %s confidence.",
              kg(a$value), format(a$week, "%d %b"), pct_text(abs(a$pct_vs_norm)),
              if (up) "above" else "below", kg(a$norm_value), a$z,
              ifelse(is.na(a$confidence), "unknown", a$confidence))
    )
    why <- character()
    if (!is.null(arrivals) && nrow(arrivals) > 0) {
      ar <- arrivals[arrivals$series_id == a$series_id & arrivals$weeks_since_data %in% 0:1, ]
      if (nrow(ar) == 1 && is.finite(ar$pct_vs_norm) && ar$signal %in% c("watch", "alert")) {
        why <- c(why, sprintf("arrivals are %s %s normal", pct_text(abs(ar$pct_vs_norm)),
                              if (ar$pct_vs_norm < 0) "below" else "above"))
      }
    }
    if (!is.null(ripple) && nrow(ripple) > 0) {
      rp <- ripple[ripple$follower == a$series_id & is.finite(ripple$source_pct_vs_norm), ]
      for (k in seq_len(nrow(rp))) {
        why <- c(why, sprintf("%s, which usually moves about %d weeks before this market, is %s %s normal",
                              esc(name(rp$source[k])), as.integer(rp$lag_weeks[k]),
                              pct_text(abs(rp$source_pct_vs_norm[k])),
                              if (rp$source_pct_vs_norm[k] < 0) "below" else "above"))
      }
    }
    if (length(why)) lines <- c(lines, paste0("Why: ", paste(why, collapse = "; "), "."))
    if (!is.null(record) && nrow(record) > 0) {
      com <- panel$commodity[match(a$series_id, panel$series_id)]
      r <- record[record$commodity %in% com & record$direction %in% a$direction, ]
      if (nrow(r) == 1 && r$alerts >= 5) {
        lines <- c(lines, sprintf(
          "Track record: of %d past %s %s alerts, %s were still %s normal 4 weeks later.",
          r$alerts, tolower(com), a$direction, pct_text(r$held), if (up) "above" else "below"))
      }
    }
    block <- paste(lines, collapse = "\n")
    if (nchar(block) > max_chars - 200) block <- paste(lines[1:2], collapse = "\n")
    block
  }, character(1))

  footer <- character()
  if (extra > 0) {
    footer <- c(footer, sprintf("%d more %s went on alert this week. See the dashboard.",
                                extra, if (extra == 1) "market" else "markets"))
  }
  if (!is.null(india) && nrow(india) > 0) {
    # A pooled norm is a rougher guide: such markets stay in the tables but
    # are not announced.
    own_norm <- if ("norm_source" %in% names(india)) !(india$norm_source %in% "pooled") else TRUE
    hot <- india[own_norm & india$status %in% "ok" & india$signal %in% "alert" & india$weeks_since_data %in% 0 &
                   is.finite(india$z) & is.finite(india$pct_vs_norm), ]
    if (nrow(hot) > 0) {
      by_crop <- table(hot$commodity)
      top <- utils::head(hot[order(-abs(hot$z)), ], 3)
      footer <- c(footer, paste0(
        "All India: ", paste(sprintf("%d %s", as.integer(by_crop), tolower(names(by_crop))),
                             collapse = ", "),
        " markets on alert. Furthest from normal: ",
        paste(sprintf("%s (%s, %s %s)", esc(top$market), esc(top$state),
                      pct_text(abs(top$pct_vs_norm)), ifelse(top$z > 0, "above", "below")),
              collapse = "; "), "."))
    }
  }
  footer <- c(footer, mp_alert_meaning())
  if (length(links)) {
    footer <- c(footer, paste(sprintf('<a href="%s">%s</a>', esc(links), esc(names(links))),
                              collapse = " | "))
  }
  head <- sprintf("<b>Mandi Pulse: %d new price %s</b>", nrow(new),
                  if (nrow(new) == 1) "alert" else "alerts")
  if (nrow(new) >= max(5, nrow(panel) / 2)) {
    head <- paste0(head, "\nThat is unusually many at once. Check the data before acting: ",
                   "a data problem can look like a nationwide crisis.")
  }

  # Pack alerts into messages under the length limit, remembering which
  # alerts each message carries.
  msgs <- character()
  carried <- list()
  cur <- head
  cur_ids <- integer()
  for (i in seq_along(blocks)) {
    if (nchar(cur) + nchar(blocks[i]) + 2 > max_chars) {
      msgs <- c(msgs, cur)
      carried <- c(carried, list(cur_ids))
      cur <- blocks[i]
      cur_ids <- i
    } else {
      cur <- paste(cur, blocks[i], sep = "\n\n")
      cur_ids <- c(cur_ids, i)
    }
  }
  tail <- paste(footer, collapse = "\n\n")
  if (nzchar(tail) && nchar(cur) + nchar(tail) + 2 > max_chars) {
    msgs <- c(msgs, cur, substr(tail, 1, max_chars))
    carried <- c(carried, list(cur_ids), list(integer()))
  } else {
    msgs <- c(msgs, if (nzchar(tail)) paste(cur, tail, sep = "\n\n") else cur)
    carried <- c(carried, list(cur_ids))
  }
  attr(msgs, "series") <- lapply(carried, function(ix) {
    tibble::tibble(series_id = shown$series_id[ix], week = as.Date(shown$week[ix]))
  })
  msgs
}

#' Send a message with a Telegram bot
#'
#' Retries when Telegram asks the bot to slow down (HTTP 429, waiting as
#' long as Telegram says), when Telegram has a server error, and when the
#' network fails. Other errors are raised as a `mp_telegram_error`
#' condition holding Telegram's error code and description, and never the
#' request, whose URL holds the token.
#'
#' @param text Message text.
#' @param token Bot token from Telegram's BotFather. Defaults to the
#'   `TELEGRAM_BOT_TOKEN` environment variable.
#' @param chat_id Chat, group or channel to send to. Defaults to
#'   `TELEGRAM_CHAT_ID`.
#' @param parse_mode `"HTML"`, or `NULL` for plain text.
#' @param max_tries Most attempts per message.
#' @param sleep Function that waits (for tests).
#' @return Invisibly, the Telegram reply.
#' @export
mp_send_telegram <- function(text, token = Sys.getenv("TELEGRAM_BOT_TOKEN"),
                             chat_id = Sys.getenv("TELEGRAM_CHAT_ID"),
                             parse_mode = "HTML", max_tries = 4, sleep = Sys.sleep) {
  token <- trimws(token)
  chat_id <- trimws(chat_id)
  if (!nzchar(token) || !nzchar(chat_id)) {
    config_error("Set TELEGRAM_BOT_TOKEN and TELEGRAM_CHAT_ID.")
  }
  # A secret pasted with stray characters fails late and unclearly; catch it
  # early, without ever printing the token.
  if (!grepl("^[0-9]+:[A-Za-z0-9_-]{20,}$", token)) {
    config_error("TELEGRAM_BOT_TOKEN does not look like a bot token (digits, a colon, then ",
                 "letters). Copy it again from @BotFather.")
  }
  if (!grepl("^-?[0-9]+$|^@[A-Za-z][A-Za-z0-9_]{4,}$", chat_id)) {
    config_error("TELEGRAM_CHAT_ID must be a number (groups and channels start with -) ",
                 "or a public channel name such as @mychannel.")
  }
  body <- list(chat_id = chat_id, text = text, disable_web_page_preview = TRUE)
  if (!is.null(parse_mode)) body$parse_mode <- parse_mode
  req <- httr2::request("https://api.telegram.org") |>
    httr2::req_url_path_append(paste0("bot", token), "sendMessage") |>
    httr2::req_body_json(body) |>
    httr2::req_timeout(30) |>
    httr2::req_error(is_error = function(resp) FALSE)
  for (i in seq_len(max_tries)) {
    # A network error object holds the request (and so the token): drop it.
    resp <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
    if (is.null(resp)) {
      if (i < max_tries) {
        sleep(min(2^i, 30))
        next
      }
      telegram_error(NA_integer_, "no answer from Telegram (network problem or timeout)")
    }
    status <- httr2::resp_status(resp)
    if (status < 400) return(invisible(httr2::resp_body_json(resp)))
    r <- telegram_reply(resp)
    if (status %in% c(429, 500, 502, 503, 504) && i < max_tries) {
      # Wait as long as Telegram asks (at most a minute), else back off.
      sleep(min(r$retry_after %||% 2^i, 60))
      next
    }
    telegram_error(status, r$description %||% "no description",
                   migrate_to = r$migrate_to, retry_after = r$retry_after)
  }
}

#' Send several messages safely
#'
#' Sends `msgs` in order, keeping to Telegram's limits and handling the
#' errors that need handling:
#'
#' * Waits `pause` seconds between messages (Telegram allows about one
#'   message a second to a chat and 20 a minute to a group).
#' * If Telegram cannot read the HTML, sends the same text as plain text.
#' * If a group was upgraded and moved to a new chat ID, sends there and
#'   warns that `TELEGRAM_CHAT_ID` should be updated.
#' * If a secret is missing or malformed, the token is wrong (401) or the
#'   bot was blocked or removed (403), stops: every other message would fail
#'   the same way.
#' * Any other failure is recorded and the next message is tried.
#'
#' @param msgs Output of [mp_alert_messages()].
#' @param chat_id Chat to send to.
#' @param pause Seconds between messages. Defaults to 3.1 for groups and
#'   channels (IDs starting with -) and 1.1 otherwise.
#' @param send Function that sends one message (for tests).
#' @param sleep Function that waits (for tests).
#' @return A tibble with one row per message: `sent` and `error`.
#' @export
mp_send_alerts <- function(msgs, chat_id = Sys.getenv("TELEGRAM_CHAT_ID"), pause = NULL,
                           send = mp_send_telegram, sleep = Sys.sleep) {
  chat_id <- trimws(chat_id)
  if (is.null(pause)) pause <- if (startsWith(chat_id, "-")) 3.1 else 1.1
  out <- tibble::tibble(message = seq_along(msgs), sent = FALSE, error = NA_character_)
  for (i in seq_along(msgs)) {
    if (i > 1) sleep(pause)
    attempt <- function(text, mode = "HTML") send(text, chat_id = chat_id, parse_mode = mode)
    res <- tryCatch({ attempt(msgs[i]); NULL }, mp_telegram_error = function(e) e)
    if (!is.null(res) && grepl("parse entities", res$description, fixed = TRUE)) {
      res <- tryCatch({ attempt(html_to_text(msgs[i]), NULL); NULL },
                      mp_telegram_error = function(e) e)
    }
    if (!is.null(res) && !is.null(res$migrate_to)) {
      warning("The Telegram group moved to chat ID ", res$migrate_to,
              ". Update the TELEGRAM_CHAT_ID secret.", call. = FALSE)
      chat_id <- as.character(res$migrate_to)
      res <- tryCatch({ attempt(msgs[i]); NULL }, mp_telegram_error = function(e) e)
    }
    if (is.null(res)) {
      out$sent[i] <- TRUE
      next
    }
    out$error[i] <- conditionMessage(res)
    # A setup problem (0), a wrong token (401) or a blocked or removed bot
    # (403) would make every other message fail the same way.
    if (res$code %in% c(0L, 401L, 403L)) {
      out$error[-seq_len(i)] <- "not sent: stopped after the error above"
      break
    }
  }
  out
}

#' Record and read alerts already sent
#'
#' Sent alerts are appended to `<dir>/sent.csv`, so [mp_new_alerts()] never
#' sends the same alert twice, even if the weekly job is run again.
#'
#' @param msgs Output of [mp_alert_messages()].
#' @param result Output of [mp_send_alerts()].
#' @param dir Log folder.
#' @param sent_on Date to record.
#' @return `mp_record_sent()`: invisibly, the number of alerts recorded.
#'   `mp_read_sent()`: the sent alerts (empty if none).
#' @export
mp_record_sent <- function(msgs, result, dir = "data/log",
                           sent_on = as.Date(format(Sys.time(), tz = "Asia/Kolkata"))) {
  carried <- attr(msgs, "series")
  ok <- result$message[result$sent]
  rows <- dplyr::bind_rows(carried[ok])
  if (nrow(rows) == 0) return(invisible(0L))
  rows <- tibble::tibble(sent_on = as.Date(sent_on), series_id = rows$series_id, week = rows$week)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  invisible(append_new(rows, file.path(dir, "sent.csv"), c("series_id", "week")))
}

#' @rdname mp_record_sent
#' @export
mp_read_sent <- function(dir = "data/log") {
  path <- file.path(dir, "sent.csv")
  if (!file.exists(path)) return(tibble::tibble(sent_on = as.Date(character()),
                                                series_id = character(), week = as.Date(character())))
  x <- tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE))
  x$week <- as.Date(x$week)
  x
}

telegram_reply <- function(resp) {
  body <- tryCatch(httr2::resp_body_json(resp), error = function(e) list())
  list(description = body$description, retry_after = body$parameters$retry_after,
       migrate_to = body$parameters$migrate_to_chat_id)
}

telegram_error <- function(code, description, migrate_to = NULL, retry_after = NULL) {
  msg <- paste0("Telegram did not accept the message",
                if (!is.na(code)) paste0(" (", code, ")") else "", ": ", description)
  rlang::abort(msg, class = "mp_telegram_error", code = as.integer(code),
               description = description, migrate_to = migrate_to, retry_after = retry_after,
               call = NULL)
}

config_error <- function(...) {
  msg <- paste0(...)
  rlang::abort(msg, class = c("mp_telegram_config", "mp_telegram_error"), code = 0L,
               description = msg, call = NULL)
}

html_to_text <- function(x) {
  x <- gsub("<[^>]+>", "", x)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&#39;", "'", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

esc <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub("\"", "&quot;", x, fixed = TRUE)
}

pct_text <- function(x) sprintf("%.0f%%", 100 * x)

#' What an alert means
#'
#' One sentence shown wherever MandiPulse shows a watch or alert: in
#' Telegram messages, the dashboard, the bulletin and the API.
#'
#' @return A character string.
#' @export
mp_alert_meaning <- function() {
  paste("A watch or alert is a statistical warning: the price is far from its usual level",
        "for this time of year. It is not a confirmed shortage or crisis.")
}
