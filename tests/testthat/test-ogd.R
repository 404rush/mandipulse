# A reply in the format the variety-wise resource really uses (checked
# 22 Dec 2026): capitalised field names, dd/mm/yyyy dates, prices sometimes
# numbers and sometimes strings, names with a trailing space.
ogd_body <- function(day = "15/12/2026", n = 2, total = n) {
  recs <- list(
    list(Arrival_Date = day, Commodity = "Onion", Commodity_Code = 23,
         District = "Nashik", Grade = "Local", Market = "APMC Lasalgaon ",
         Max_Price = 2600, Min_Price = 1000, Modal_Price = 2351,
         State = "Maharashtra", Variety = "Red"),
    list(Arrival_Date = day, Commodity = "Onion", Commodity_Code = "23",
         District = "Nashik", Grade = "Local", Market = "Lasalgaon(Niphad) ",
         Max_Price = "2400", Min_Price = "800", Modal_Price = "2197.5300000000002",
         State = "Maharashtra", Variety = "Red")
  )[seq_len(n)]
  list(status = "ok", total = total, count = n, records = recs)
}

test_that("one day is fetched with the right filters and cleaned", {
  seen <- NULL
  httr2::local_mocked_responses(function(req) {
    seen <<- req$url
    httr2::response_json(body = ogd_body())
  })
  out <- mp_fetch_ogd_day("Onion", as.Date("2026-12-15"), key = "test")
  expect_match(seen, mp_ogd_resource(), fixed = TRUE)
  expect_match(URLdecode(seen), "filters[Commodity]=Onion", fixed = TRUE)
  expect_match(URLdecode(seen), "filters[Arrival_Date]=15-12-2026", fixed = TRUE)
  expect_equal(nrow(out), 2)
  expect_equal(out$arrival_date, as.Date(c("2026-12-15", "2026-12-15")))
  expect_equal(sort(out$modal_price), c(2197.53, 2351), tolerance = 1e-6)
  expect_equal(sort(out$market), c("APMC Lasalgaon", "Lasalgaon(Niphad)"))
})

test_that("an error reply is an error, not an empty day", {
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(body = list(error = "Rate limit exceeded"))
  })
  expect_error(mp_fetch_ogd_day("Onion", as.Date("2026-12-15"), key = "test"),
               "Rate limit exceeded")
})

# A fake fetcher: n_markets rows a day, prices that depend on the day.
fake_fetch <- function(fail_after = Inf) {
  calls <- 0
  function(commodity, date) {
    calls <<- calls + 1
    if (calls > fail_after) stop("Rate limit exceeded")
    tibble::tibble(
      state = "Maharashtra", district = "Nashik",
      market = c("APMC Lasalgaon", "APMC Pimpalgaon Baswant"),
      commodity = commodity, variety = "Red", grade = "Local",
      arrival_date = as.Date(date), min_price = 1000, max_price = 3000,
      modal_price = 2000 + as.numeric(as.Date(date) - as.Date("2026-01-01")),
      price_order_ok = TRUE, fetched_at = Sys.time()
    )
  }
}

test_that("the backfill saves progress, stops on errors and carries on", {
  dir <- withr::local_tempdir()
  # Stops after 7 requests (a rate limit, say); what it got is saved.
  res1 <- mp_ogd_backfill("2026-11-20", "2026-12-10", commodities = c("Onion", "Tomato"),
                          dir = dir, refresh_days = 3, fetch_day = fake_fetch(fail_after = 7))
  expect_equal(res1$fetched, 7)
  expect_match(res1$stopped, "Rate limit")
  log1 <- read.csv(file.path(dir, "fetched.csv"))
  expect_equal(nrow(log1), 7)
  # Recent days come first: both commodities' last 3 days.
  expect_equal(sum(as.Date(log1$date) > as.Date("2026-12-07")), 6)

  # The next run fetches only what is missing, plus the refresh window.
  res2 <- mp_ogd_backfill("2026-11-20", "2026-12-10", commodities = c("Onion", "Tomato"),
                          dir = dir, refresh_days = 3, fetch_day = fake_fetch())
  expect_equal(res2$stopped, "finished")
  expect_equal(res2$remaining, 0)
  expect_equal(res2$fetched, 2 * 21 - 7 + 6)

  d <- mp_read_ogd(dir)
  expect_equal(nrow(d), 2 * 21 * 2)            # 2 commodities, 21 days, 2 markets
  expect_false(anyDuplicated(d[c("market", "commodity", "arrival_date")]) > 0)
  expect_setequal(list.files(dir, recursive = TRUE),
                  c("fetched.csv", "onion/2026-11.parquet", "onion/2026-12.parquet",
                    "tomato/2026-11.parquet", "tomato/2026-12.parquet"))
})

test_that("fetching unchanged days again rewrites identical files", {
  dir <- withr::local_tempdir()
  mp_ogd_backfill("2026-12-01", "2026-12-05", commodities = "Onion", dir = dir,
                  refresh_days = 5, fetch_day = fake_fetch())
  f <- file.path(dir, "onion", "2026-12.parquet")
  before <- unname(tools::md5sum(f))
  Sys.sleep(1.1)
  mp_ogd_backfill("2026-12-01", "2026-12-05", commodities = "Onion", dir = dir,
                  refresh_days = 5, fetch_day = fake_fetch())
  expect_equal(unname(tools::md5sum(f)), before)
})

test_that("a day with no records is logged, so it is not asked for again", {
  dir <- withr::local_tempdir()
  empty <- function(commodity, date) fake_fetch()(commodity, date)[0, ]
  mp_ogd_backfill("2026-12-01", "2026-12-03", commodities = "Onion", dir = dir,
                  refresh_days = 0, fetch_day = empty)
  log <- read.csv(file.path(dir, "fetched.csv"))
  expect_equal(nrow(log), 3)
  expect_true(all(log$records == 0))
  res <- mp_ogd_backfill("2026-12-01", "2026-12-03", commodities = "Onion", dir = dir,
                         refresh_days = 0, fetch_day = function(...) stop("should not be called"))
  expect_equal(res$fetched, 0)
  expect_equal(nrow(mp_read_ogd(dir)), 0)
})

test_that("the same record from two sources counts once", {
  a <- fake_fetch()("Onion", as.Date("2026-12-15"))
  b <- a
  b$market <- c("Lasalgaon APMC", "Pimpalgaon Baswant APMC")   # daily feed spelling
  c <- a[1, ]
  c$variety <- "Pole"
  out <- mp_combine_prices(a, b, c)
  expect_equal(nrow(out), 3)
})

test_that("impossible prices are dropped, real extremes are kept", {
  day <- as.Date("2026-12-15")
  mk <- function(market, price, date = day, crop = "Onion") {
    tibble::tibble(state = "Punjab", market = market, commodity = crop, variety = "Other",
                   grade = "FAQ", arrival_date = date, modal_price = price)
  }
  normal <- mk(paste("Market", 1:20), seq(1800, 2600, length.out = 20))
  odd <- dplyr::bind_rows(
    mk("Patti APMC", 1),             # Rs 0.01 per kg: a typing error
    mk("Kollengode", 65000),          # Rs 650 per kg
    mk("Hot market", 7500),           # 3.5 times the median: a real local spike
    mk("Cheap market", 400)           # a fifth of the median: kept
  )
  out <- mp_combine_prices(normal, odd)
  expect_setequal(attr(out, "implausible")$market, c("Patti APMC", "Kollengode"))
  expect_true(all(c("Hot market", "Cheap market") %in% out$market))
  expect_equal(nrow(out), 22)
  # Turned off, every record stays.
  expect_equal(nrow(mp_combine_prices(normal, odd, implausible = NULL)), 24)

  # A thin day is judged against the month: one record is not its own median.
  thin <- mk("Lonely market", 50, date = day + 1)
  out2 <- mp_combine_prices(normal, thin)
  expect_equal(attr(out2, "implausible")$market, "Lonely market")
  # Crops are judged separately.
  tom <- mk(paste("T", 1:6), c(300, 320, 340, 360, 380, 400), crop = "Tomato")
  expect_equal(nrow(attr(mp_combine_prices(normal, tom), "implausible")), 0)
})
