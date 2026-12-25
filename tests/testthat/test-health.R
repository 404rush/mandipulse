# Health check: data freshness and page status.

health_repo <- function(raw = "2026-12-25", ogd = "2026-12-24", origin = "2026-12-21",
                        logged = "2026-12-22") {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  dir.create(file.path(dir, "data", "raw", paste0("arrival_date=", raw)), recursive = TRUE)
  dir.create(file.path(dir, "data", "ogd")); dir.create(file.path(dir, "data", "analysis"))
  dir.create(file.path(dir, "data", "log"))
  utils::write.csv(data.frame(commodity = "Onion", date = c("2026-12-01", ogd)),
                   file.path(dir, "data", "ogd", "fetched.csv"), row.names = FALSE)
  utils::write.csv(data.frame(series_id = "a", origin = origin),
                   file.path(dir, "data", "analysis", "forecasts.csv"), row.names = FALSE)
  utils::write.csv(data.frame(logged_on = logged, series_id = "a"),
                   file.path(dir, "data", "log", "forecasts.csv"), row.names = FALSE)
  dir
}

test_that("fresh data passes every check", {
  dir <- health_repo()
  h <- mp_health_check(dir, today = as.Date("2026-12-26"))
  expect_equal(h$check, c("daily_fetch", "history_backfill", "weekly_analysis", "live_log"))
  expect_true(all(h$ok))
  expect_equal(h$value[1], "2026-12-25")
})

test_that("stale or missing data fails with a reason", {
  dir <- health_repo(raw = "2026-12-20", origin = "2026-12-01")
  unlink(file.path(dir, "data", "log"), recursive = TRUE)
  h <- mp_health_check(dir, today = as.Date("2026-12-26"))
  expect_equal(h$ok, c(FALSE, TRUE, FALSE, FALSE))
  expect_match(h$detail[1], "6 days old (limit 3)", fixed = TRUE)
  expect_equal(h$detail[4], "No data found")
})

test_that("pages that do not answer fail", {
  dir <- health_repo()
  h <- mp_health_check(dir, today = as.Date("2026-12-26"),
                       urls = c(nowhere = "http://127.0.0.1:9/"))
  expect_false(h$ok[h$check == "nowhere"])
  expect_match(h$detail[h$check == "nowhere"], "No answer", fixed = TRUE)
})
