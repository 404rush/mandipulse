#' Markets that went on alert this week
#'
#' A market is new on alert if it is on alert in its latest week and was not
#' on alert the week before, according to the permanent log
#' ([mp_log_week()]). On the very first logged week every alert is new.
#'
#' @param latest Output of [mp_latest_status()] for prices.
#' @param log_alerts The `alerts` element of [mp_read_log()].
#' @return The rows of `latest` that are new alerts.
#' @export
mp_new_alerts <- function(latest, log_alerts) {
  cur <- latest[latest$signal %in% "alert" & latest$weeks_since_data %in% 0, ]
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
#' @param new Output of [mp_new_alerts()].
#' @param arrivals Output of [mp_latest_status()] for arrivals (optional).
#' @param ripple Ripple watch table (optional).
#' @param record Output of [mp_alert_record()] (optional).
#' @param india Output of [mp_india_latest()] (optional).
#' @param panel Output of [mp_load_panel()].
#' @param links Named character vector of links for the footer.
#' @param max_chars Longest message; longer text is split between alerts.
#' @return A character vector of messages (empty if there is nothing new).
#' @export
mp_alert_messages <- function(new, panel, arrivals = NULL, ripple = NULL, record = NULL,
                              india = NULL,
                              links = c(Dashboard = "https://404rush.shinyapps.io/mandipulse/",
                                        Bulletin = "https://404rush.github.io/mandipulse/"),
                              max_chars = 3500) {
  if (nrow(new) == 0) return(character())
  name <- function(id) {
    p <- panel[match(id, panel$series_id), ]
    paste0(p$commodity, ", ", p$live_market)
  }
  kg <- function(x) sprintf("Rs %.2f/kg", x / 100)
  blocks <- vapply(seq_len(nrow(new)), function(i) {
    a <- new[i, ]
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
      if (nrow(ar) == 1 && !is.na(ar$pct_vs_norm) && ar$signal %in% c("watch", "alert")) {
        why <- c(why, sprintf("arrivals are %s %s normal", pct_text(abs(ar$pct_vs_norm)),
                              if (ar$pct_vs_norm < 0) "below" else "above"))
      }
    }
    if (!is.null(ripple) && nrow(ripple) > 0) {
      rp <- ripple[ripple$follower == a$series_id, ]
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
      r <- record[record$commodity == com & record$direction == a$direction, ]
      if (nrow(r) == 1 && r$alerts >= 5) {
        lines <- c(lines, sprintf(
          "Track record: of %d past %s %s alerts, %s were still %s normal 4 weeks later.",
          r$alerts, tolower(com), a$direction, pct_text(r$held), if (up) "above" else "below"))
      }
    }
    paste(lines, collapse = "\n")
  }, character(1))

  footer <- character()
  if (!is.null(india) && nrow(india) > 0) {
    hot <- india[india$status %in% "ok" & india$signal %in% "alert" & india$weeks_since_data %in% 0, ]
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
  if (length(links)) {
    footer <- c(footer, paste(sprintf('<a href="%s">%s</a>', links, names(links)), collapse = " | "))
  }
  head <- sprintf("<b>Mandi Pulse: %d new price %s</b>", length(blocks),
                  if (length(blocks) == 1) "alert" else "alerts")

  # Pack alerts into messages under the length limit.
  msgs <- character()
  cur <- head
  for (b in blocks) {
    if (nchar(cur) + nchar(b) + 2 > max_chars) {
      msgs <- c(msgs, cur)
      cur <- b
    } else cur <- paste(cur, b, sep = "\n\n")
  }
  tail <- paste(footer, collapse = "\n\n")
  if (nzchar(tail)) {
    if (nchar(cur) + nchar(tail) + 2 > max_chars) msgs <- c(msgs, cur, tail) else
      msgs <- c(msgs, paste(cur, tail, sep = "\n\n"))
  } else msgs <- c(msgs, cur)
  msgs
}

#' Send a message with a Telegram bot
#'
#' @param text Message text (HTML).
#' @param token Bot token from Telegram's BotFather. Defaults to the
#'   `TELEGRAM_BOT_TOKEN` environment variable.
#' @param chat_id Chat, group or channel to send to. Defaults to
#'   `TELEGRAM_CHAT_ID`.
#' @return Invisibly, the Telegram reply.
#' @export
mp_send_telegram <- function(text, token = Sys.getenv("TELEGRAM_BOT_TOKEN"),
                             chat_id = Sys.getenv("TELEGRAM_CHAT_ID")) {
  if (!nzchar(token) || !nzchar(chat_id)) {
    stop("Set TELEGRAM_BOT_TOKEN and TELEGRAM_CHAT_ID.", call. = FALSE)
  }
  req <- httr2::request("https://api.telegram.org") |>
    httr2::req_url_path_append(paste0("bot", token), "sendMessage") |>
    httr2::req_body_json(list(chat_id = chat_id, text = text, parse_mode = "HTML",
                              disable_web_page_preview = TRUE)) |>
    httr2::req_retry(max_tries = 3)
  # The request URL holds the token, and httr2's errors keep the request.
  # Raise a fresh error with only Telegram's own description instead.
  resp <- tryCatch(httr2::req_perform(req), error = function(e) {
    why <- tryCatch(httr2::resp_body_json(e$resp)$description, error = function(e2) NULL)
    stop("Telegram did not accept the message: ",
         why %||% "no answer (check the network and the bot token)", call. = FALSE)
  })
  invisible(httr2::resp_body_json(resp))
}

esc <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

pct_text <- function(x) sprintf("%.0f%%", 100 * x)
