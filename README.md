# Forecasting 150 Food Items in 10 Walmart Stores

A 12-week sales forecast for every item in every store, built in R and scored on weeks it had never seen. A Power BI dashboard shows a planner where it missed and what likely went with each miss.

**For individual items in individual stores, the forecast missed by 43.8% of units sold. Repeating last year's sales missed by 70.6%.** It has two weak spots: it did not clearly beat a standard method called ETS (exponential smoothing), and it ran 9.7% too low.

| Forecast | Error, Items in Stores | Error, Total | Bias |
|---|---:|---:|---:|
| **Final Forecast** | **43.8%** | **9.7%** | **-9.7%** |
| ETS | 44.4% | 6.8% | -3.0% |
| 13-Week Moving Average | 49.7% | 8.9% | -8.4% |
| Same Week Last Year | 70.6% | 12.9% | -12.3% |

*Final test, February 27 to May 20, 2016. Error is WAPE: units missed divided by units sold, so lower is better. Bias below zero means the forecast was too low.*

## Where to Start

- **[One-page summary](report/summary.pdf)** for a planning manager: what improved, what didn't, and what to do about it.
- **[Full report](https://pct1992-hub.github.io/retail-demand-forecasting/)**: how the forecast was built, tested, and where it fell short.
- **[Method](report/method.md)**: every rule, written down before the final test.

## The Dashboard

![Exceptions page: items in stores ranked by how far the forecast missed](report/dashboard_pages/1_exceptions.jpg)

The other pages cover [every level from the total down to one item](report/dashboard_pages/2_forecast_explorer.jpg), [accuracy and bias](report/dashboard_pages/3_accuracy_and_bias.jpg), and [method and limits](report/dashboard_pages/4_method_and_limits.jpg).

## How It Works

1. **Sample.** 150 food items drawn at random, 50 each from high, medium, and low sellers, in all 10 stores.
2. **Forecast.** The final number is the plain average of three forecasts: a regression using price and SNAP (food benefit) days, ETS, and a 13-week moving average.
3. **Add up.** Store, state, department, and total forecasts are the sums of the item forecasts, so every level agrees.
4. **Test.** I chose the method on 2014 and early 2015 sales and froze it. Then I scored the last 12 weeks once.

## What I Learned

- **Averaging helped more than the drivers did.** On the year before the test, SNAP days cut error by 0.4 points and price made no clear difference. Averaging the three methods cut it by 1.8.
- **A small sample misled me.** On 20 items the regression clearly beat the moving average. On 150 items that lead was gone.
- **Good item forecasts don't guarantee good totals.** The final forecast was the most accurate for items in stores, but ETS was better at every level above that.

## Limits

- Sales are not demand. The data has no stock records, so a zero could be an empty shelf.
- Prices in the forecast weeks are treated as known in advance.
- The final test is one 12-week season, and the data ends in May 2016.
- Items with many zero weeks don't have their own method yet. That and safety stock are the planned next steps.

## Run It Yourself

Kaggle's rules don't allow the data to be shared, so this repository has the code and summary results only.

1. Accept the rules for the [M5 Forecasting - Accuracy](https://www.kaggle.com/competitions/m5-forecasting-accuracy/data) competition on Kaggle.
2. Download the full zip file and save it as `data/raw/m5-forecasting-accuracy.zip`.
3. Install the R packages: `install.packages(c("data.table", "tidyverse", "fable", "tsibble", "jsonlite", "scales", "knitr", "rmarkdown", "ragg"))`
4. From the project folder, run `Rscript run_all.R`. It took about 40 minutes on an 8-core desktop. My own rebuild from the zip file matched every published result.
5. Rebuild the report with `quarto render report/report.qmd`, and the summary with `quarto render report/summary.qmd`.

To see the dashboard, open `dashboard/Demand Forecast.pbip` in Power BI Desktop and choose Refresh. If it reports a cyclic reference, refresh again.

Built with R 4.6.2, fable 0.5.0, and Quarto 1.10.19 on Windows.

## What's in Here

| Folder | Contents |
|---|---|
| `R/` | Scripts, numbered in order. `run_all.R` runs them. |
| `report/` | Report, one-page summary, method, and dashboard pictures |
| `report/results/` | Summary tables behind the report. No item-level data. |
| `data/` | Checksums, so you can confirm you have the same Kaggle files |

---

By Peter Thompson. Data: M5 Forecasting - Accuracy, Kaggle. Walmart did not review this work.
