#' Turn a parsed API response into a tibble
#'
#' @param body The response body parsed with
#'   `jsonlite::fromJSON()` or `httr2::resp_body_json(simplifyVector = TRUE)`.
#' @return A tibble with snake_case names and every column as character, so
#'   type decisions happen in one place: [mp_clean_prices()].
#' @export
mp_parse_response <- function(body) {
  recs <- body$records
  if (is.null(recs) || length(recs) == 0 || NROW(recs) == 0) {
    return(tibble::tibble())
  }
  out <- tibble::as_tibble(recs)
  out[] <- lapply(out, function(col) {
    col <- as.character(col)
    col[col %in% c("", "NA", "NR")] <- NA_character_
    col
  })
  names(out) <- mp_clean_names(names(out))
  out
}

#' Convert field names to snake_case
#'
#' data.gov.in resources disagree on casing ("Arrival_Date" vs
#' "arrival_date"), so every name goes through here.
#'
#' @param x Character vector of names.
#' @return Lower-case names with runs of other characters replaced by `_`.
#' @export
mp_clean_names <- function(x) {
  x <- tolower(x)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}
