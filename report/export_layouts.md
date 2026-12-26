# Dashboard File Layouts

Four files, written by `R/18_export.R` to `data/processed/dashboard/`. The script checks that every score matches the published results. The files stay off GitHub because they carry Kaggle item data.

## Design Choices

1. **Test label on every result.** `test_set` is "Clean test" (February 2016) or "Seen during development" (the three earlier starts). They should never be averaged together.
2. **`items.csv` has one row per item in each store, not per item.** The variability group depends on the store for 119 of the 150 items.
3. **Dollar columns in `forecasts.csv`.** Price is filled only for items in stores. Dollars at higher levels are added up from there, since an average price would give wrong totals.
4. **Ranges only for item, item-store and store-department rows.** Higher up, the 80% range held far too rarely: 42% to 53% of weeks for the total, 56% to 62% for states, and 68% to 72% for stores and departments. Those are blank.
5. **No holiday label in `exceptions.csv`.** I tried one. It tagged 14.5% of all rows but 1.8% of the largest misses, so it would mostly mislead.

## forecasts.csv

One row per test start, week, level, place, item and model. 405,360 rows, about 55 MB.

| Column | Meaning |
|---|---|
| test_set | Clean test, or Seen during development |
| start_week, week_start | First forecast week of the test, and the week being forecast (weeks start on Saturday) |
| weeks_ahead | 1 to 12 |
| level | total, state, store, department, store-department, item, item-store |
| state_id, store_id, dept_id, item_id | "All" where the level doesn't split by it |
| item_store | Key that links to `items.csv`; "All" above item-store |
| model | Final forecast, ETS, Driver model, Moving average, Same week last year |
| forecast_units, actual_units | Units |
| lower_units, upper_units | 80% range, for the final forecast only |
| forecast_dollars, actual_dollars | Units times that week's price |
| price | Item-store rows only |

Every chart must be filtered to one level and one model. Otherwise sales are counted several times.

## accuracy.csv

One row per test label, level, segment, weeks-ahead group and model. 990 rows.

| Column | Meaning |
|---|---|
| test_set, level, model | As above |
| segment_type, segment | All, Volume group, Variability group, Intermittent, Department, State, Store, or Long gaps left out. Segments are item-store only |
| weeks_ahead_group | All, 1-4, 5-12 |
| wape, accuracy | Total miss divided by units sold, and 1 minus that |
| bias | Below zero means the forecast was too low |
| fva | WAPE of same week last year minus this model's WAPE. Above zero means it helped |
| actual_units, abs_miss_units, net_miss_units | The pieces behind the ratios, so Power BI can check or combine them |

## items.csv

One row per item in each store. 1,500 rows. Groups use only sales from before the test year.

| Column | Meaning |
|---|---|
| item_store | Key, such as "FOODS_3_382 CA_3" |
| item_id, store_id, state_id, dept_id | Where it belongs |
| volume_group | high, medium, low |
| variability_group | X (steady), Y (variable), Z (erratic), too new |
| intermittent, had_long_gap | True or false |
| weeks_of_history | Weeks on sale before the test year |

## exceptions.csv

One row per item, store and 12-week test. 5,968 rows; 32 are missing because the item wasn't on sale yet when the test started.

| Column | Meaning |
|---|---|
| test_set, start_week, end_week | The 12-week period. `end_week` is the start of its last week |
| rank | 1 is the largest net miss in units in that test |
| item_store, item_id, store_id, state_id, dept_id | Which item and where |
| actual_units, forecast_units, miss_units | 12-week totals. Miss is forecast minus actual |
| direction | Over or Under |
| abs_miss_units | Weekly misses added up without cancelling out |
| miss_dollars | Net miss at each week's price |
| weeks_outside_range | Weeks (0 to 12) where sales fell outside the 80% range |
| price_change | Average price in the test against the 13 weeks before |
| likely_driver | One label, from the rules below |

### Likely driver rules

The first rule that fits wins. These are associations seen after the fact, not proof of cause.

| Order | Label | Rule | Share of 100 largest misses per test |
|---|---|---|---|
| 1 | Stopped selling | Forecast too high, 4 or more zero weeks in a row, and it was selling before | 16.8% |
| 2 | Came back after a gap | Forecast too low, and no sales in the 4 weeks before the start | 15.2% |
| 3 | New item | On sale for under a year | 2.0% |
| 4 | Price change | Price up 5% or more and forecast too high, or down 5% or more and too low | 7.8% |
| 5 | Trend before the start | Sales had moved 25% or more in the direction of the miss, last 13 weeks against the 13 before | 18.5% |
| 6 | No visible cause | None of the above | 39.8% |

The data has no stock or promotion records, so "Stopped selling" could be an empty shelf or a dropped item, and "No visible cause" could hide a promotion.
