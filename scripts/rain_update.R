# Weekly rainfall and daily highs at the producing hubs, from NASA POWER
# (free, no key).
# Run by .github/workflows/rain-update.yaml. Refetches the whole record
# each time (one request per hub), so late corrections at the source are
# picked up, and writes weekly totals to data/rain/weekly.csv.
library(mandipulse)
daily <- mp_fetch_rain(mp_rain_points(), start = "1991-01-01", end = Sys.Date() - 1)
weekly <- mp_rain_weekly(daily)
dir.create("data/rain", showWarnings = FALSE)
utils::write.csv(weekly[c("series_id", "week", "rain_mm", "days", "tmax_c", "hot_days")],
                 "data/rain/weekly.csv",
                 row.names = FALSE, na = "")
cat(nrow(weekly), "hub-weeks;", length(unique(weekly$series_id)), "hubs; latest week",
    format(max(weekly$week[!is.na(weekly$rain_mm)])), "\n")
