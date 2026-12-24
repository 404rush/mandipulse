# Send this week's new price alerts to Telegram.
#
#   Rscript scripts/notify_telegram.R
#
# Needs TELEGRAM_BOT_TOKEN and TELEGRAM_CHAT_ID. Without them it prints the
# messages it would send and stops, so the weekly run never fails for lack
# of a bot. Nothing is sent in a week with no new alerts.
#
# Safe to run twice: alerts that were sent are recorded in
# data/log/sent.csv and never sent again. Nothing is sent from stale data
# or when the log cannot be read.

library(mandipulse)

read <- function(name) {
  path <- file.path("data/analysis", paste0(name, ".csv"))
  if (!file.exists(path)) return(NULL)
  x <- tryCatch(utils::read.csv(path, stringsAsFactors = FALSE), error = function(e) NULL)
  if (is.null(x)) return(NULL)
  for (d in intersect(c("week", "as_of"), names(x))) x[[d]] <- as.Date(x[[d]])
  x
}

latest <- read("latest_prices")
if (is.null(latest) || nrow(latest) == 0) {
  cat("::warning::No analysis tables yet; nothing to send.\n")
  quit(status = 0)
}
# If the log or the sent list cannot be read, every alert would look new and
# everything would be sent again. Send nothing instead.
log <- tryCatch(mp_read_log("data/log"), error = function(e) e)
sent <- tryCatch(mp_read_sent("data/log"), error = function(e) e)
if (inherits(log, "error") || inherits(sent, "error")) {
  cat("::warning::Could not read data/log (", conditionMessage(if (inherits(log, "error")) log else sent),
      "). No alerts sent.\n", sep = "")
  quit(status = 0)
}

new <- mp_new_alerts(latest, log$alerts, sent)
if (!is.null(attr(new, "held_back"))) {
  cat("::warning::", attr(new, "held_back"), "\n", sep = "")
  quit(status = 0)
}
msgs <- mp_alert_messages(new, mp_panel(), arrivals = read("latest_arrivals"),
                          ripple = read("ripple_watch"), record = read("alert_record"),
                          india = read("india_latest"))
if (length(msgs) == 0) {
  cat("No new alerts this week. Nothing sent.\n")
  quit(status = 0)
}
if (!nzchar(trimws(Sys.getenv("TELEGRAM_BOT_TOKEN"))) ||
    !nzchar(trimws(Sys.getenv("TELEGRAM_CHAT_ID")))) {
  cat("TELEGRAM_BOT_TOKEN or TELEGRAM_CHAT_ID is not set. Would have sent:\n\n")
  cat(msgs, sep = "\n\n----\n\n")
  quit(status = 0)
}

res <- withCallingHandlers(
  mp_send_alerts(msgs),
  warning = function(w) {
    cat("::warning::", conditionMessage(w), "\n", sep = "")
    invokeRestart("muffleWarning")
  }
)
n <- mp_record_sent(msgs, res)
cat("Sent", sum(res$sent), "of", length(msgs), "message(s), covering", n, "alert(s).\n")
if (any(!res$sent)) {
  for (e in unique(stats::na.omit(res$error))) cat("::warning::", e, "\n", sep = "")
  quit(status = 1)
}
