# Weekly prices with a yearly cycle, slow upward drift and noise, on the log
# scale. `shock` adds a log-scale jump to the last `shock_weeks` weeks.
synth_weekly <- function(n = 520, series_id = "s", seed = 1, start = as.Date("2015-01-05"),
                         base = 1500, amp = 0.35, noise = 0.08,
                         shock = 0, shock_weeks = 0) {
  set.seed(seed)
  week <- seq(start, by = 7, length.out = n)
  woy <- as.integer(format(week, "%V"))
  y <- log(base) + 0.0012 * seq_len(n) + amp * sin(2 * pi * woy / 52) + rnorm(n, 0, noise)
  if (shock_weeks > 0) {
    idx <- (n - shock_weeks + 1):n
    y[idx] <- y[idx] + shock
  }
  tibble::tibble(series_id = series_id, week = week, value = exp(y),
                 n_days = 5L, filled = FALSE, implausible = FALSE)
}
