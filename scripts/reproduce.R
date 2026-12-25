# Rebuild the headline numbers from the stored data and compare them with
# the committed tables. Anyone can run it, with no API key:
#
#   Rscript scripts/reproduce.R [repository-dir] [output.csv]
#
# The repository should be checked out at the commit that last wrote
# data/analysis/forecast_accuracy.csv (the reproduce workflow does this), so
# the code and data are exactly the ones that made the numbers. It rebuilds:
#   * forecast_accuracy.csv: backtest accuracy on origins from 2019
#   * event_check.csv: crises caught and false alarms by threshold
# and exits with status 1 if any value differs by more than rounding.
suppressMessages(library(mandipulse))
args <- commandArgs(TRUE)
dir <- if (length(args) >= 1) args[1] else "."
out <- if (length(args) >= 2) normalizePath(args[2], mustWork = FALSE) else "reproduce.csv"
setwd(dir)
message("mandipulse ", utils::packageVersion("mandipulse"), " in ", getwd())

panel <- mp_load_panel()
history <- mp_read_history("data/history", "prices")
live <- mp_combine_prices(mp_read_store("data/raw"), mp_read_agmarknet_dir("data/manual"),
                          mp_read_ogd("data/ogd"))
weekly <- mp_weekly_series(mp_series_daily(panel, history, live), "modal_price")

message("Backtest (a minute or two)...")
bt <- mp_backtest(weekly, panel, start = "2012-01-02")
rebuilt <- list(
  forecast_accuracy = mp_backtest_summary(bt[bt$origin >= as.Date("2019-01-01"), ],
                                          by = c("model", "h")),
  event_check = mp_event_check(mp_detect_shocks(weekly, realtime = TRUE), panel)
)
keys <- list(forecast_accuracy = c("model", "h"), event_check = "z_threshold")

compare <- function(name) {
  old <- utils::read.csv(file.path("data", "analysis", paste0(name, ".csv")))
  new <- as.data.frame(rebuilt[[name]])
  k <- keys[[name]]
  m <- merge(old, new, by = k, suffixes = c(".committed", ".rebuilt"), all = TRUE)
  vals <- setdiff(intersect(names(old), names(new)), k)
  rows <- lapply(vals, function(v) {
    a <- m[[paste0(v, ".committed")]]; b <- round(m[[paste0(v, ".rebuilt")]], 4)
    data.frame(table = name, key = do.call(paste, c(m[k], sep = " / ")), value = v,
               committed = a, rebuilt = b,
               match = (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) <= 1e-4))
  })
  do.call(rbind, rows)
}
res <- do.call(rbind, lapply(names(rebuilt), compare))
utils::write.csv(res, out, row.names = FALSE)
cat(sprintf("%d of %d values match (%s)\n", sum(res$match), nrow(res), out))
if (!all(res$match)) {
  print(utils::head(res[!res$match, ], 20), row.names = FALSE)
  quit(status = 1)
}
