test_that("the daily summary uses the median across markets", {
  p <- mp_keep_commodities(fixture_prices())
  s <- mp_daily_summary(p)
  tomato_19 <- s[s$commodity == "Tomato" & s$arrival_date == as.Date("2026-12-19"), ]
  expect_equal(tomato_19$n_markets, 1)
  expect_equal(tomato_19$median_modal, 1800)
  expect_false("Banana" %in% s$commodity)
})

test_that("snapshots round-trip and same-day reruns keep the newest row", {
  skip_if_not_installed("nanoparquet")
  dir <- withr::local_tempdir()
  p <- fixture_prices()

  paths <- mp_write_snapshot(p, dir)
  expect_length(paths, 2) # 18 and 19 December
  expect_equal(nrow(mp_read_store(dir)), nrow(p))

  newer <- p[p$market == "Azadpur", ]
  newer$modal_price <- 2000
  newer$fetched_at <- newer$fetched_at + 3600
  mp_write_snapshot(newer, dir)

  stored <- mp_read_store(dir)
  expect_equal(nrow(stored), nrow(p))
  expect_equal(stored$modal_price[stored$market == "Azadpur"], 2000)
})
