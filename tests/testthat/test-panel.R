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
