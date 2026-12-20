# Download CEDA history for the market panel.
#
#   Rscript scripts/ceda_backfill.R            # skip files already saved
#   REFRESH=true Rscript scripts/ceda_backfill.R  # download everything again
#
# Needs CEDA_API_KEY. If the key is missing or has expired, the script says
# so and exits without failing: history already saved stays in the repo.

library(mandipulse)

warn <- function(msg) {
  # Shows as a yellow annotation on GitHub Actions, a plain line elsewhere.
  cat("::warning::", msg, "\n", sep = "")
  quit(status = 0)
}

if (!nzchar(Sys.getenv("CEDA_API_KEY"))) {
  warn("CEDA_API_KEY is not set, so CEDA history was not downloaded.")
}

refresh <- tolower(Sys.getenv("REFRESH", "false")) == "true"
resolved_path <- "data/history/panel_resolved.csv"
panel <- mp_panel()

expired <- function(e) {
  warn(paste0("CEDA rejected the API key (HTTP ", httr2::resp_status(e$resp),
              "). It has probably expired; renew it at https://api.ceda.ashoka.edu.in/ ",
              "and update the CEDA_API_KEY secret."))
}

tryCatch(
  {
    # Only ask CEDA to match names again if a CEDA-facing column changed;
    # edits to the live market names need no CEDA call.
    resolved <- mp_load_panel(resolved_path, panel)
    if (!"market_id" %in% names(resolved) || anyNA(resolved$market_id)) {
      message("Matching panel names to CEDA IDs...")
      resolved <- mp_resolve_panel(panel)
      dir.create(dirname(resolved_path), recursive = TRUE, showWarnings = FALSE)
      utils::write.csv(resolved, resolved_path, row.names = FALSE, na = "")
    }
    paths <- mp_ceda_backfill(resolved, refresh = refresh)
    message("Done: ", length(paths), " files in data/history")
  },
  httr2_http_401 = expired,
  httr2_http_403 = expired
)
