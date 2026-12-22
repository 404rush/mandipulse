# Build and top up price history for every market from data.gov.in's
# "Variety-wise Daily Market Prices" resource.
#
#   Rscript scripts/ogd_backfill.R
#   OGD_START=2022-01-01 OGD_BUDGET_MINUTES=300 Rscript scripts/ogd_backfill.R
#
# Needs DATA_GOV_IN_API_KEY (the same key as the daily job). Progress is
# saved as it goes, so a run that stops early (time budget, rate limit) is
# carried on by the next one.

library(mandipulse)

if (!nzchar(Sys.getenv("DATA_GOV_IN_API_KEY"))) {
  cat("::error::DATA_GOV_IN_API_KEY is not set.\n")
  quit(status = 1)
}

start <- Sys.getenv("OGD_START", "2022-01-01")
budget <- as.numeric(Sys.getenv("OGD_BUDGET_MINUTES", "60"))

res <- mp_ogd_backfill(start = start, budget_minutes = budget)

if (res$fetched == 0 && startsWith(res$stopped, "error")) {
  # Nothing worked at all: most likely a bad key or the service is down.
  cat("::error::", res$stopped, "\n", sep = "")
  quit(status = 1)
}
if (startsWith(res$stopped, "error")) {
  # Some days were saved; the rest will be fetched next run.
  cat("::warning::Stopped early (", res$stopped, "). Progress was saved.\n", sep = "")
}
if (res$remaining > 0) {
  cat("::notice::", res$remaining, " commodity-days are still missing. ",
      "The next run carries on.\n", sep = "")
}
