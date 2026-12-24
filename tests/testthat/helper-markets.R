# Simulated markets shared by the forecast and leakage tests.

# Producer: seasonal prices whose deviations mean-revert (AR(1), phi 0.85).
# Consumer: copies the producer's deviation 3 weeks later, plus noise.
ripple_markets <- function(n = 560, seed = 31, phi = 0.85) {
  set.seed(seed)
  week <- seq(as.Date("2008-01-07"), by = 7, length.out = n)
  woy <- as.integer(format(week, "%V"))
  dev <- as.numeric(stats::filter(rnorm(n + 3, 0, 0.09), phi, method = "recursive"))
  prod <- log(1200) + 0.3 * sin(2 * pi * woy / 52) + dev[4:(n + 3)]
  cons <- log(1800) + 0.25 * sin(2 * pi * (woy - 4) / 52) + dev[1:n] + rnorm(n, 0, 0.02)
  mk <- function(id, y) tibble::tibble(series_id = id, week = week, value = exp(y),
                                       n_days = 5L, filled = FALSE, implausible = FALSE)
  dplyr::bind_rows(mk("onion_hub", prod), mk("onion_city", cons))
}
ripple_panel <- tibble::tibble(series_id = c("onion_hub", "onion_city"), commodity = "Onion",
                               role = c("producer", "consumer"), live_market = c("Hub", "City"))
