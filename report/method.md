# Forecasting method, frozen December 25, 2026

This is the method that will be scored once on the February 2016 test. Every choice was made on earlier data. Nothing below changes after that test is opened.

## What it forecasts

Weekly units for 150 Foods items in 10 Walmart stores, 12 weeks ahead. Items were drawn at random, 50 each from the high, medium and low volume groups.

## The forecast

Each item-store forecast is the plain average of three forecasts:

1. **Driver model.** Regression with ARIMA errors on log units, using SNAP days per week and price against the item's usual price (its median over the past 26 weeks). It uses the middle forecast (median).
2. **ETS.** Exponential smoothing, with a damped trend where it helps and no yearly cycle.
3. **Moving average** of the last 13 weeks.

Store, state, department and total forecasts are the sums of the item-store forecasts.

## Rules inside the method

- **Before launch:** missing, not zero. An item not yet on sale in a store at the start date gets no forecast.
- **Long gaps:** runs of 8 or more zero weeks are left out when the driver model learns an item's normal level, and bridged for ETS. They stay in the data and in the scores.
- **Gap at the start date:** if an item has sold nothing for at least 4 weeks, and chance alone would explain that less than 1% of the time, the driver model and ETS are scaled down. The scale comes from how past Foods items came back after gaps of similar length.
- **Price guards:** price is used only if the item has had at least 8 weeks at a price 1% or more from usual. Planned prices are held to the range already seen. If the model finds that a higher price sells more, price is dropped for that item.
- **Short histories:** series with under 26 normal weeks use an 8-week average adjusted for SNAP, holidays and season in place of the driver model and ETS.
- **80% ranges:** set from past misses, by volume group and weeks ahead (1 to 4, 5 to 12).

## How it was chosen

All choices used four start dates in the year before the test (June 2014 to February 2015). Error is WAPE for items in stores.

| Option | Error | Bias |
|---|---|---|
| **Average of three** | **51.0%** | 0.4% |
| SNAP only | 52.8% | -1.9% |
| Driver model (SNAP and price) | 52.8% | -2.1% |
| Previous driver model (step 5) | 53.1% | -1.2% |
| ETS | 53.8% | 5.2% |
| Moving average | 54.0% | 3.8% |
| Same week last year | 72.6% | 8.4% |

The average of three beat the moving average from all four start dates. The gain is 3.0 points, with a 95% range of 2.1 to 3.9 across items. The 80% ranges held 80% of actual sales on start dates left out of the calculation.

Five ways of making the levels agree were compared. Structural weighting averaged 17.8% error across levels and adding up the items averaged 18.3%. The rule, set in advance, keeps the simpler method when the gap is under half a point.

## What the final test will report

- **Main measure:** item-store WAPE against the 13-week moving average, with a range across items.
- **Also:** WAPE at every level, bias, how often the 80% range held, and the comparison with same week last year.
- The three earlier test starts (June, September and December 2015) will be shown separately. They were looked at while the method was being developed, so they are not a clean test.
- The result is published whether or not the method wins.

## Limits

- Sales are not demand. The data can't say whether a zero was an empty shelf, a pause or no interest.
- Planned prices are assumed to be known 12 weeks ahead.
- One 12-week period is a small test. It covers late February to mid-May 2016 only.
- SNAP and price add little on their own. Most of the gain comes from averaging and the gap rule.
