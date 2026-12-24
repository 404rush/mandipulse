# Send this week's new price alerts to Telegram.
#
#   Rscript scripts/notify_telegram.R
#
# Needs TELEGRAM_BOT_TOKEN and TELEGRAM_CHAT_ID. Without them it prints the
# messages it would send and stops, so the weekly run never fails for lack
# of a bot. Nothing is sent in a week with no new alerts.

library(mandipulse)

read <- function(name) {
  path <- file.path("data/analysis", paste0(name, ".csv"))
  if (!file.exists(path)) return(NULL)
  x <- utils::read.csv(path, stringsAsFactors = FALSE)
  for (d in intersect(c("week", "as_of"), names(x))) x[[d]] <- as.Date(x[[d]])
  x
}

latest <- read("latest_prices")
if (is.null(latest)) {
  cat("::warning::No analysis tables yet; nothing to send.\n")
  quit(status = 0)
}
new <- mp_new_alerts(latest, mp_read_log("data/log")$alerts)
msgs <- mp_alert_messages(new, mp_panel(), arrivals = read("latest_arrivals"),
                          ripple = read("ripple_watch"), record = read("alert_record"),
                          india = read("india_latest"))
if (length(msgs) == 0) {
  cat("No new alerts this week. Nothing sent.\n")
  quit(status = 0)
}
if (!nzchar(Sys.getenv("TELEGRAM_BOT_TOKEN")) || !nzchar(Sys.getenv("TELEGRAM_CHAT_ID"))) {
  cat("TELEGRAM_BOT_TOKEN or TELEGRAM_CHAT_ID is not set. Would have sent:\n\n")
  cat(msgs, sep = "\n\n----\n\n")
  quit(status = 0)
}
for (m in msgs) mp_send_telegram(m)
cat("Sent", length(msgs), "message(s) for", nrow(new), "new alert(s).\n")
