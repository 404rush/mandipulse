rec <- function(market, dates, price = 2000, state = "Maharashtra", district = "Nashik",
                commodity = "Onion") {
  tibble::tibble(state = state, district = district, market = market, commodity = commodity,
                 variety = "Red", grade = "Local", arrival_date = as.Date(dates),
                 modal_price = price)
}

test_that("each market and commodity becomes one daily series", {
  d <- seq(as.Date("2025-01-01"), by = 1, length.out = 10)
  prices <- dplyr::bind_rows(
    rec("APMC Lasalgaon", d, 2000),
    rec("Lasalgaon APMC", d, 2200),            # same market, other spelling
    rec("Lasalgaon(Niphad)", d, 1800),         # a sub-yard stays separate
    rec("APMC Lasalgaon", d, 900, commodity = "Potato"),
    rec("Agra", d, 1200, state = "Uttar Pradesh", district = "Agra", commodity = "Rice")
  )
  out <- mp_india_daily(prices)
  expect_setequal(out$info$series_id,
                  c("onion|maharashtra|lasalgaon", "onion|maharashtra|lasalgaonniphad",
                    "potato|maharashtra|lasalgaon"))
  las <- out$daily[out$daily$series_id == "onion|maharashtra|lasalgaon", ]
  expect_equal(nrow(las), 10)
  expect_equal(unique(las$modal_price), 2100)  # median of the two spellings
  expect_equal(unique(las$n_lots), 2L)
})

test_that("a market renamed at the portal move stays one series", {
  old <- seq(as.Date("2025-06-01"), as.Date("2025-11-03"), by = 1)
  new <- seq(as.Date("2025-11-20"), as.Date("2026-03-01"), by = 1)
  prices <- dplyr::bind_rows(
    rec("Pimpalgaon", old, 2000),
    rec("APMC Pimpalgaon Baswant", new, 2100),
    # Same district, but no name overlap: not joined.
    rec("Satana", old, 1900),
    rec("APMC Devala", new, 1950),
    # Name overlap, but a different district: not joined.
    rec("Chandwad", old, 1700, district = "Pune"),
    rec("APMC Chandwad Bazar", new, 1750)
  )
  out <- mp_india_daily(prices)
  pim <- out$info[out$info$series_id == "onion|maharashtra|pimpalgaonbaswant", ]
  expect_equal(nrow(pim), 1)
  expect_equal(pim$market, "APMC Pimpalgaon Baswant")
  expect_equal(pim$former_name, "Pimpalgaon")
  expect_equal(pim$first_date, as.Date("2025-06-01"))
  expect_equal(nrow(out$daily[out$daily$series_id == pim$series_id, ]),
               length(old) + length(new))
  expect_true(all(c("onion|maharashtra|satana", "onion|maharashtra|devala",
                    "onion|maharashtra|chandwad", "onion|maharashtra|chandwadbazar") %in%
                    out$info$series_id))
})

test_that("two possible successors means no join", {
  old <- seq(as.Date("2025-06-01"), as.Date("2025-11-03"), by = 1)
  new <- seq(as.Date("2025-11-20"), as.Date("2026-03-01"), by = 1)
  prices <- dplyr::bind_rows(
    rec("Pune", old), rec("Pune(Manjri)", new), rec("Pune(Moshi)", new)
  )
  out <- mp_india_daily(prices)
  expect_equal(nrow(out$info), 3)
  expect_true(all(is.na(out$info$former_name)))
})

test_that("the all-India signals find a planted spike and summarise by state", {
  set.seed(4)
  weeks <- seq(as.Date("2022-01-03"), by = 7, length.out = 200)
  season <- function(w) 0.2 * sin(2 * pi * as.integer(format(w, "%V")) / 52)
  mk <- function(market, state, spike) {
    y <- 7.6 + season(weeks) + stats::rnorm(length(weeks), 0, 0.05)
    if (spike) y[198:200] <- y[198:200] + log(2.5)
    rec(market, weeks, exp(y), state = state, district = market)
  }
  prices <- dplyr::bind_rows(mk("A", "Maharashtra", TRUE), mk("B", "Maharashtra", FALSE),
                             mk("C", "Karnataka", FALSE))
  d <- mp_india_daily(prices)
  shocks <- mp_detect_shocks(mp_weekly_series(d$daily), min_weeks = 104)
  latest <- mp_india_latest(shocks, d$info)
  expect_equal(nrow(latest), 3)
  expect_equal(latest$market[1], "A")
  expect_equal(latest$signal[1], "alert")
  expect_equal(latest$signal[-1], c("normal", "normal"))
  st <- mp_india_states(latest)
  mh <- st[st$state == "Maharashtra", ]
  expect_equal(mh$markets, 2L)
  expect_equal(mh$alerts_up, 1L)
  expect_equal(st$alerts_up[st$state == "Karnataka"], 0L)
})

test_that("no data gives empty tables with the right columns", {
  d <- mp_india_daily(tibble::tibble())
  expect_equal(nrow(d$daily), 0)
  latest <- mp_india_latest(mp_detect_shocks(mp_weekly_series(d$daily)), d$info)
  expect_equal(nrow(latest), 0)
  expect_true(all(c("state", "market", "signal") %in% names(latest)))
  expect_equal(nrow(mp_india_states(latest)), 0)
})

test_that("a market with exactly two years of data does not stop the pipeline", {
  # stl() refuses a series of exactly 104 weeks ("less than two periods").
  # This failed the weekly run on 23 Dec 2026.
  wk <- function(n) seq(as.Date("2023-01-02"), by = 7, length.out = n)
  set.seed(2)
  v <- function(n) exp(7.5 + 0.2 * sin(2 * pi * seq_len(n) / 52) + rnorm(n, 0, 0.05))
  expect_null(mp_seasonal_profile(wk(104), v(104), min_weeks = 104))
  expect_false(is.null(mp_seasonal_profile(wk(105), v(105), min_weeks = 104)))

  w <- dplyr::bind_rows(
    tibble::tibble(series_id = "a", week = wk(104), value = v(104)),
    tibble::tibble(series_id = "b", week = wk(150), value = v(150))
  )
  w$n_days <- 5L
  w$filled <- FALSE
  w$implausible <- FALSE
  s <- mp_detect_shocks(w, min_weeks = 104)
  expect_equal(unique(s$status[s$series_id == "a"]), "insufficient_history")
  expect_true("ok" %in% s$status[s$series_id == "b"])
})

test_that("market names lose stray spaces", {
  expect_equal(
    tidy_name(c("Pattukottai(Uzhavar Sandhai )", "New Grain Market , Panchkula APMC",
                "Jodhpur (F&V) APMC", "  Kolar  APMC ", NA)),
    c("Pattukottai (Uzhavar Sandhai)", "New Grain Market, Panchkula APMC",
      "Jodhpur (F&V) APMC", "Kolar APMC", NA)
  )
})
