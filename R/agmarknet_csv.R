#' Read a price report downloaded from agmarknet.gov.in
#'
#' Agmarknet 2.0 sits behind a CAPTCHA, so these files are downloaded by
#' hand. They are useful for filling the gap between CEDA's last monthly
#' update and the day the live pipeline started. Save the "Daily Price
#' Report" CSV exports in `data/manual/` and the weekly pipeline picks them
#' up.
#'
#' The first line of the export is a title; the second is the header.
#'
#' @param path Path to one CSV export.
#' @return A tibble in the same shape as [mp_clean_prices()] output, so it
#'   can be combined with the live store.
#' @export
mp_read_agmarknet_csv <- function(path) {
  raw <- utils::read.csv(path, skip = 1, colClasses = "character",
                         check.names = FALSE, strip.white = TRUE)
  names(raw) <- trimws(names(raw))
  need <- c("Price Date", "Commodity", "State/UT", "District", "Market",
            "Variety", "Grade", "Min Price", "Max Price", "Modal Price")
  missing <- setdiff(need, names(raw))
  if (length(missing) > 0) {
    stop(basename(path), " is not an Agmarknet price report (missing: ",
         paste(missing, collapse = ", "), ")", call. = FALSE)
  }
  if ("Price Unit" %in% names(raw)) {
    units <- setdiff(unique(trimws(raw[["Price Unit"]])), c("", NA))
    if (length(setdiff(units, "Rs./Quintal")) > 0) {
      stop(basename(path), " has unexpected price unit(s): ",
           paste(units, collapse = ", "), call. = FALSE)
    }
  }
  out <- tibble::tibble(
    state = raw[["State/UT"]],
    district = raw[["District"]],
    market = sub("^APMC\\s+", "", raw[["Market"]], ignore.case = TRUE),
    commodity = raw[["Commodity"]],
    variety = raw[["Variety"]],
    grade = raw[["Grade"]],
    arrival_date = format(as.Date(trimws(raw[["Price Date"]]), format = "%d-%m-%Y"), "%d/%m/%Y"),
    min_price = raw[["Min Price"]],
    max_price = raw[["Max Price"]],
    modal_price = raw[["Modal Price"]]
  )
  mp_clean_prices(out, fetched_at = file.mtime(path))
}

#' Read every Agmarknet export in a folder
#'
#' @param dir Folder of CSV exports.
#' @return One tibble, or an empty one if the folder has none.
#' @export
mp_read_agmarknet_dir <- function(dir = "data/manual") {
  files <- list.files(dir, pattern = "\\.csv$", full.names = TRUE)
  if (length(files) == 0) return(tibble::tibble())
  dplyr::bind_rows(lapply(files, mp_read_agmarknet_csv))
}
