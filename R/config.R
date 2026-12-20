#' @importFrom rlang .data
NULL

# Resource ID of "Current Daily Price of Various Commodities from Various
# Markets (Mandi)" on data.gov.in. Override with MANDIPULSE_RESOURCE_ID.
.default_resource_id <- "9ef84268-d588-465a-a308-a864a43d0070"

.base_url <- "https://api.data.gov.in/resource"

# Columns every cleaned price table must have, in this order.
.price_cols <- c(
  "state", "district", "market", "commodity", "variety", "grade",
  "arrival_date", "min_price", "max_price", "modal_price"
)

# One row per market, commodity, variety and grade on a given day.
.key_cols <- c(
  "arrival_date", "state", "district", "market",
  "commodity", "variety", "grade"
)

#' Commodities the pipeline tracks
#'
#' Names exactly as Agmarknet spells them. Pass your own vector to the
#' fetch and filter functions to track something else.
#'
#' @return A character vector.
#' @export
mp_watchlist <- function() {
  c("Tomato", "Onion", "Potato")
}

resource_id <- function() {
  id <- Sys.getenv("MANDIPULSE_RESOURCE_ID")
  if (nzchar(id)) id else .default_resource_id
}
