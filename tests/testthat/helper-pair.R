# Two markets where B follows A's seasonally adjusted moves two weeks later.
leader_pair <- function(seed = 21, n = 600, lag = 2) {
  set.seed(seed)
  week <- seq(as.Date("2008-01-07"), by = 7, length.out = n)
  woy <- as.integer(format(week, "%V"))
  common <- cumsum(rnorm(n + lag, 0, 0.06)) # random-walk shocks at A
  a <- log(1000) + 0.3 * sin(2 * pi * woy / 52) + common[(lag + 1):(n + lag)] + rnorm(n, 0, 0.02)
  b <- log(1400) + 0.2 * cos(2 * pi * woy / 52) + common[1:n] + rnorm(n, 0, 0.02)
  mk <- function(id, y) tibble::tibble(series_id = id, week = week, value = exp(y),
                                       n_days = 5L, filled = FALSE, implausible = FALSE)
  dplyr::bind_rows(mk("onion_a", a), mk("onion_b", b))
}

pair_panel <- tibble::tibble(series_id = c("onion_a", "onion_b"),
                             commodity = "Onion", role = c("producer", "consumer"),
                             live_market = c("A", "B"))
