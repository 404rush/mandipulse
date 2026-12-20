fixture_body <- function() {
  jsonlite::fromJSON(test_path("fixtures", "sample_response.json"))
}

fixture_prices <- function() {
  mp_clean_prices(
    mp_parse_response(fixture_body()),
    fetched_at = as.POSIXct("2026-12-19 12:30:00", tz = "UTC")
  )
}
