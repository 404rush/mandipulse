# Roadmap

Ideas accepted for later versions (26 December 2026), with what each
needs. Nothing here is built yet unless it says so.
When an item ships, move it to `NEWS.md` and delete it here.

## Design rule

MandiPulse shows expected prices, ranges, risks and costs. It does not
tell anyone to sell, hold or buy. Every number it shows can be checked
against what happened (see the live log).

## Next (can be built quick)

| # | Item | What it does | Needs | Notes |
|---|---|---|---|---|
| 1 | Net price at nearby mandis | For a crop and a starting place, list nearby mandis with the latest price, the 1 to 4 week forecast range, and that price minus costs the user enters (transport per km, commission %, fees, expected weight loss %) | Coordinates for each mandi (the India Data Portal copy of Agmarknet lists latitude and longitude per market; licence `[TO CONFIRM]`), or district centres as a fallback | Covers both selling help and price gaps between mandis. No default costs are invented. Modal prices mix varieties and grades, so a price gap is not a margin; say so on the page. Weekly data only: no 7-day daily forecast |
| 2 | Hindi alerts | The Telegram alert in Hindi, as a second channel or a bilingual message | Every template checked in Hindi before use | Example: "Azadpur mandi mein pyaaz ke daam saamanya se 18% zyada hain." Other languages later |
| 3 | Store or sell, for onion and potato | User enters storage fee, monthly loss %, interest rate and selling costs; the page shows the forecast range at 1 to 4 weeks against selling now, net of those costs | Item 1's cost inputs; the forecast intervals | Storage decisions run for months, the forecast for 4 weeks: say so. Pair it with a backtest: how a simple "hold if the forecast beats costs" rule would have done since 2019, labelled as a simulation |
| 4 | Forecast record page | Every logged forecast with its actual price, error, whether it fell in the 80% range, and the "no change" error, searchable by market | `data/log/forecasts.csv` and `mp_score_log()` (both exist since 1.2.0) | Mostly exists; this makes each record visible in the dashboard and API |
| 5 | Accuracy and calibration view | One dashboard tab: error and 80%-range coverage by crop, market, horizon and season, and in crisis weeks against ordinary weeks | Existing tables: `forecast_accuracy`, `forecast_accuracy_by_market`, `forecast_breakdown` | Per-crop and per-market accuracy already exist in the data; they are not on the dashboard yet |

## Later (more work)

| # | Item | What it does | Needs |
|---|---|---|---|
| 6 | Heat at the hubs | Add temperature (NASA POWER `T2M_MAX`) next to rain: heatwave flags in the bulletin and a second term in the rain experiment | The 1.5.0 rain code |
| 7 | Drift check | Compare live-log errors over the last 12 weeks with the backtest; flag in the health check when they drift apart | A few months of scored live forecasts |
| 8 | Data-quality score per market | One score from reporting gaps, repeated prices and dropped records, shown next to each market | `data_quality.csv` (exists since 1.4.0) |
| 9 | Why the forecast moved | One line per forecast: how much comes from the pull back toward normal and how much from the leading market | The ripple model's parts |
| 10 | Policy events | A sourced list of export bans, minimum export prices, stock limits and buffer releases for tomato, onion and potato, marked on the charts | Manual entries from PIB and ministry notices, each with its source |
| 11 | Market network over time | The spillover network refitted on rolling windows, showing only links that hold across periods, with their uncertainty | `mp_spillovers()` and `mp_plot_network()` (exist) |
| 12 | Map of India | Markets on a map, coloured by how far their price is from normal | Item 1's coordinates; `leaflet` (free) |
| 13 | Rain to distant markets | How rain at producing hubs shows up in city prices, and with what delay | A year or more of the 1.5.0 rain data |

## Needs users or a new data source

| # | Item | Needs |
|---|---|---|
| 14 | Live arrival volumes | A feed that carries arrival tonnes (Agmarknet 2.0 shows them but has no official API) |
| 15 | Pilot with a farmer producer organisation | An FPO that wants to try it; a way to record decisions and outcomes with consent |
| 16 | Impact report | Item 15's records; until then, no claim of economic impact |
| 17 | Seasonal production estimates as context | Government horticulture estimates, which come a few times a year: context, not a weekly signal |

## Considered and not adopted

| Idea | Why not |
|---|---|
| "Sell today or wait?" as a recommendation | Against the design rule; item 3 shows outcomes and costs instead |
| 7-day daily forecasts | The data and models are weekly, and one week ahead the forecast is in effect "no change" |
| WhatsApp or SMS alerts | Both cost money per message; Telegram is free |
| Transport-disruption signals | No free, systematic source |
| MSP comparison | The Government fixes MSPs for 22 mandated crops, and vegetables are not among them; tomato, onion and potato are handled under the Market Intervention Scheme instead (item 10 can record such interventions) |
| Arrival-volume forecasting | No live arrivals to forecast (item 14 first) |
| Renaming it an "intelligence platform" | Adds no capability |
