test_that("the shipped panel is valid", {
  panel <- mp_panel()
  expect_gt(nrow(panel), 10)
  expect_setequal(unique(panel$commodity), c("Onion", "Tomato", "Potato"))
  expect_true(all(panel$role %in% c("producer", "consumer")))
  expect_true(all(c(23, 24, 78) %in% panel$ceda_commodity_id))
})

test_that("duplicate series IDs are rejected", {
  path <- withr::local_tempfile(fileext = ".csv")
  p <- small_panel()
  p$series_id[2] <- p$series_id[1]
  utils::write.csv(p, path, row.names = FALSE)
  expect_error(mp_panel(path), "Duplicate series_id")
})

test_that("saved CEDA IDs are reused unless a CEDA-facing column changed", {
  path <- withr::local_tempfile(fileext = ".csv")
  resolved <- small_panel()
  resolved$census_state_id <- 27L
  resolved$census_district_id <- 516L
  resolved$ceda_district_name <- "Nashik"
  resolved$market_id <- 101:104
  resolved$ceda_market_name <- resolved$ceda_market
  utils::write.csv(resolved, path, row.names = FALSE, na = "")

  now <- small_panel()
  now$live_market[2] <- "Pimpalgaon Baswant" # live name only: IDs kept
  now$ceda_market[3] <- "Kolar Main"         # CEDA name: must re-resolve
  loaded <- mp_load_panel(path, now)
  expect_equal(loaded$live_market[2], "Pimpalgaon Baswant")
  expect_equal(loaded$market_id, c(101L, 102L, NA, 104L))
})

test_that("coverage shows matches and suggests near-miss market names", {
  live <- tibble::tibble(
    state = c("Maharashtra", "Maharashtra", "Karnataka"),
    market = c("Lasalgaon", "Pimpalgaon Baswant(Saykheda)", "Kolar"),
    commodity = c("Onion", "Onion", "Tomato"),
    arrival_date = as.Date(c("2026-12-19", "2026-12-19", "2026-12-18"))
  )
  cov <- mp_panel_coverage(small_panel(), live)
  expect_equal(cov$live_rows, c(1, 0, 1, 0))
  expect_equal(cov$candidates[2], "Pimpalgaon Baswant(Saykheda)")
  expect_equal(cov$live_last_date[3], as.Date("2026-12-18"))
})
