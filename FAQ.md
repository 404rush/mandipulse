# Frequently asked questions

Questions about what MandiPulse can and cannot show, and how far to trust
its results. Numbers are from the data of 26 December 2026 (version 1.8.0)
unless stated. The [README](README.md) has the methods in full, and
[NEWS.md](NEWS.md) lists what changed in each version.

**Contents**

* [Forecasting](#forecasting)
* [Alerts](#alerts)
* [Data](#data)
* [Testing and validation](#testing-and-validation)
* [Using the results](#using-the-results)

## Forecasting

### Does the model only work on past data?

It might, and that is the main reason for the frozen rules. The forecast
model was chosen on 2012 to 2018 and then tested on 2019 onwards, which it
had not seen. But every release since has looked at 2019 onwards again (to
clean data, check calibration, test rainfall), so that period is no longer
a clean test. On 27 December 2026 the thresholds, the seasonal norm and the
forecast model were frozen (`inst/extdata/frozen_rules.csv`), and a test
fails if any of them changes without a new freeze date. Forecasts published
after the freeze are scored apart from everything before. As of this
version none has been scored yet, so there is no clean answer yet. It will
take a few months of weekly forecasts.

### Does the model selection favour models that did well in the past?

All model choice was made on 2012 to 2018, before the test period. Six
models and two standard benchmarks (ETS and ARIMA) were compared, and one
model, the blend, is used for every market. Choosing a model per market on
2012 to 2018 did no better on 2019 onwards, so that was not adopted. Any
choice among several models carries some luck. The frozen live record is
the check that does not depend on that choice.

### Is the 12% improvement real?

Four weeks ahead, the blend's error is 12% lower than "no change" over
2019 to 2026, with a 90% range of 9% to 15% from a block bootstrap. The
Diebold-Mariano test, with a correction for small samples, gives p below
0.001. It holds for each crop (onion 9%, potato 12%, tomato 14%).

It is not even across years. The gain is significant in 2020 to 2024 (14%
to 20%), absent in 2019 (-1%), and smaller and not significant in 2025 (7%)
and 2026 (9%). So the average leans on the middle years, and it is not
known yet whether it holds now. The `reproduce` workflow rebuilds these
numbers on a fresh machine every month. That shows the code gives the same
answer, not that the answer is right; no one else has tested it.

### Why is the one-week forecast barely better than "no change"?

Because next week's price is mostly this week's price. One week ahead the
blend is 2% better than "no change" (range 0% to 3%, p 0.11), and in 2019
and 2026 it was worse. Treat the one-week forecast as "no change". The
blend helps at 2 to 4 weeks.

### Do the forecast ranges hold in a crisis?

Not well. The 80% ranges hold about 80% of outcomes in ordinary weeks, but
only 56% to 61% in weeks inside known crises, and most misses are above
the range. Read the ranges as typical uncertainty, not as the worst case.

### Does missing data make forecasts worse?

Yes, by a measurable amount. When 9 to 12 of the last 13 weeks had a real
price, the 4-week error is 24.4% against 22.1% with all 13, and the gain
over "no change" falls from 13% to 9%. Gaps of up to three weeks are
filled by joining the real prices on either side, and those filled weeks
never count as real prices in scoring. The backtest has too few forecasts made on sparser data to say
how much worse they are.

### Does rain or heat improve the forecasts?

No. Rain at the eight producing hubs changed forecast errors by 1% or less.
Adding heat made onion forecasts 2% to 5% worse. Both are shown as context
in the bulletin and are not used in the forecasts. One link holds in the
history: rain twice the normal at Burdwan goes with potato prices at
Farukhabad about 5% higher four weeks later. That is one pair out of 210
tests.

## Alerts

### Are the alert thresholds just fitted to past crises?

Partly, yes. They were chosen against 9 documented crises. Leaving one
crisis out at a time picked the same alert level, z = 2.25, all nine times,
and that caught 63% of the cases of the crisis left out. But all nine were
in view while the method was built.

To test on spikes nobody picked, version 1.8.0 finds them with a fixed
rule: a price at least 30% higher than four weeks earlier, and at least 30%
above the usual price for that month in the three years before. Of 170
such spikes outside the known crises since 2008, the alerts, as they would
have looked at the time, reached watch within four weeks for 43% and alert
for 15%. From 2019 on, it was 31% and 9%. The method catches large
documented crises much better than smaller spikes. The thresholds were not
changed after seeing this. A change would be a new rule, with a new freeze
date.

### How often are alerts wrong?

At the alert level, a market raises about one alarm every three years
outside the known crises (0.36 per market per year). About 40% of alarm
episodes start within four weeks of a fixed-rule spike, and at least 31%
start inside a known crisis. Some of the rest are real but smaller moves
and some are false; MandiPulse cannot yet say how many of each.

### Is an alert a confirmed crisis?

No. A watch or alert is a statistical warning: the price is far from its
usual level for this time of year. It is not a confirmed shortage or
crisis. This sentence appears in every Telegram message, on the dashboard,
in the bulletin and in the API.

### Do alerts come early?

No. At the alert level they come a median of 2.4 weeks after a crisis
begins: they confirm a move that is under way. Earlier signs come from the
forecasts, the ripple watch (a leading market already moving) and, in the
history, arrivals falling short.

## Data

### Is the mandi price what farmers get?

No. MandiPulse uses the modal wholesale price at a mandi. A farmer gets
less after transport, commission, market fees, grading and weight loss.
The Net price page lets a seller enter their own costs, but MandiPulse has
no data on what farmers actually receive.

### Do the data sources use different methods?

A panel market's history comes from CEDA (Ashoka University) up to October
2025 and from data.gov.in after that. Both are built from Agmarknet. Where
both have the same market and week (2,256 weeks in 2022 to 2025), they are
within 5% of each other in 99% of weeks, so the switch is not a break in
the series. Agmarknet itself has known problems: modal prices mix grades
and varieties, some mandis report impossible prices, and some repeat last
week's price. Impossible prices are dropped and repeats are flagged, and
every record left out is listed in `data/analysis/data_quality.csv`.

### Does it cover all major agricultural markets in India?

It covers every market that reports these crops to Agmarknet, not every
market in India. In the last four weeks, 976 onion, 891 potato and 1,010
tomato markets reported, close to the usual numbers. Coverage changes:
no Kerala market has appeared in the data.gov.in feed since May 2026,
against about 60 per crop before. Markets that never report to Agmarknet
are not counted anywhere, so MandiPulse cannot say what share of India's
trade it misses. The panel of 13 market series is a choice of large
producing and consuming mandis, not a sample of India.

### How is data quality shown?

Each all-India market gets a grade (A, B or C) from how often it reported
a fresh price in the last year and how many of its prices were repeated or
impossible. Markets with little history borrow a seasonal pattern from
long-history markets of the same crop and state, and their readings are
always marked low confidence and never sent as Telegram alerts.

## Testing and validation

### Do the passing tests prove the model is right?

No. The automated tests check that the code does what it is meant to do:
for example, that a planted spike is found, that forecasts never use data
from after their date, and that the permanent log only grows. Whether the
method is any good is a separate question, answered by the backtests, the
fixed-rule spikes and, in time, the frozen live record.

### Has anyone validated it independently?

No. There is no peer review and no outside replication. What exists: the
code and data are public, the `reproduce` workflow rebuilds the headline
numbers on a fresh machine each month (a first run matched all 190
values), and anyone can run `scripts/reproduce.R` with no API key.

### Has it been tested on new data?

Not enough yet. Forecasts have been logged since December 2026 and are
never changed. Those published after the freeze on 27 December 2026 are the
clean test, and none had been scored at this version. Expect a few months
before the live numbers mean much.

### Was it tested on crises that were not used in development?

Yes, in two ways, and neither is complete. Leaving one crisis out at a time
tests the threshold choice, but every crisis was seen while the method was
built. The fixed-rule spikes were not chosen by hand, and the method does
poorly on them (see Alerts). Spikes after the freeze will be the first
fully unseen test, and they are scored separately on the dashboard's
Accuracy page.

## Using the results

### Does it work in real markets?

Unknown. Passing tests and backtests do not show that anyone makes better
decisions with it. There are no known users and no evidence of any
economic effect. The automated runs are checked every evening, and a
failure opens a GitHub issue, so the system's running is watched. Its use
is not.

### Should I sell, hold or buy based on it?

MandiPulse does not tell anyone to sell, hold or buy. It shows expected
prices, ranges, risks and costs, and every number can be checked against
what happened.

### Can I check the numbers myself?

Yes. Every weekly table is in `data/analysis/` in the repository, the API
serves them as JSON, the permanent log is in `data/log/`, and
`scripts/reproduce.R` rebuilds the backtest and crisis numbers from the
saved data.
