# Daily health check, run by .github/workflows/health.yaml.
# Writes data/health/status.csv (the latest result) and appends a line per
# check to data/health/history.csv. Exits with status 1 if any check failed,
# so the workflow can open an issue.
library(mandipulse)

urls <- c(bulletin = "https://404rush.github.io/mandipulse/")
# Opening the dashboard starts it and uses free-plan active hours, so it is
# checked once a week (Mondays) instead of every day.
if (format(Sys.Date(), "%u") == "1" || Sys.getenv("CHECK_DASHBOARD") == "true") {
  urls <- c(urls, dashboard = "https://404rush.shinyapps.io/mandipulse/")
}

status <- mp_health_check(".", today = Sys.Date(), urls = urls)
status$checked_on <- format(Sys.Date())
print(status, row.names = FALSE)

dir.create("data/health", showWarnings = FALSE, recursive = TRUE)
utils::write.csv(status, "data/health/status.csv", row.names = FALSE)
hist_file <- "data/health/history.csv"
utils::write.table(status, hist_file, sep = ",", row.names = FALSE,
                   col.names = !file.exists(hist_file), append = file.exists(hist_file))

failed <- status[!status$ok, ]
if (nrow(failed) > 0) {
  writeLines(c(paste0("MandiPulse health check failed on ", format(Sys.Date()), "."), "",
               "| Check | Detail |", "| --- | --- |",
               sprintf("| %s | %s |", failed$check, failed$detail)),
             "health_issue.md")
  quit(status = 1)
}
