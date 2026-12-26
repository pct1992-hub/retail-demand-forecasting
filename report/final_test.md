# Result of the locked test, February 27 to May 20, 2016

Scored once, on December 26, 2026, with the method frozen the day before. 150 Foods items in 10 stores, 12 weeks, 196,665 units sold.

Error is WAPE: total absolute miss divided by units sold. Lower is better.

| Forecast | Item-store | Item | Department | Store | Total | Bias |
|---|---|---|---|---|---|---|
| **Frozen average of three** | **43.8%** | 26.5% | 11.2% | 10.9% | 9.7% | -9.7% |
| ETS alone | 44.4% | 25.0% | 7.6% | 8.4% | 6.8% | -3.0% |
| Driver model alone | 45.8% | 29.3% | 17.7% | 17.8% | 17.7% | -17.7% |
| 13-week moving average | 49.7% | 32.9% | 13.2% | 11.3% | 8.9% | -8.4% |
| Same week last year | 70.6% | 44.3% | 15.8% | 17.6% | 12.9% | -12.3% |

## What it shows

- At item-store level the frozen method cut error by 26.8 points against last year and 5.9 points against the moving average (95% range 3.5 to 8.9, resampling items).
- It did not clearly beat ETS alone: 0.6 points, range -1.0 to 2.2.
- At total level it lost to ETS and to the moving average.
- It forecast 9.7% too low. The driver model was 17.7% low and pulled the average down.
- The 80% range held 82.2% of the time.
- Leaving out long zero-sales gaps, item-store error was 41.8%, against 46.6% for the moving average.

## Limits

- This is one 12-week window. The range reflects which items were picked, not how another season would go.
- Prices and SNAP days in the forecast weeks were treated as known in advance.
- The three earlier test starts had been looked at during development, so they are not a clean test. There the method scored 51.8%, against 54.8% for the moving average and 53.4% for ETS.

Rerun the checks with `R/17_check_final_test.R`.
