# Check the saved weekly table against the raw files. Runs after 02_clean.R.

source("R/02_clean.R")

saved <- read_csv(file.path(OUT_DIR, "weekly.csv"), show_col_types = FALSE,
                  col_types = cols(events = "c", event_types = "c"))
checks <- list()
check <- function(name, found, expected, pass = isTRUE(all.equal(found, expected))) {
  checks[[length(checks) + 1]] <<- tibble(check = name, found = as.character(found),
                                          expected = as.character(expected),
                                          result = if (pass) "PASS" else "FAIL")
}
note <- function(name, found) {
  checks[[length(checks) + 1]] <<- tibble(check = name, found = as.character(found),
                                          expected = NA, result = "INFO")
}

# Raw files against the published M5 dimensions
check("Sales rows (3,049 items x 10 stores)", nrow(sales), 30490)
check("Days of sales", length(day_cols), 1941)
check("First day", format(min(sold_days$date)), "2011-01-29")
check("Last day", format(max(sold_days$date)), "2016-05-22")
check("Duplicate item-store rows in sales", sum(duplicated(sales[, .(item_id, store_id)])), 0)
check("Duplicate item-store-week rows in prices", sum(duplicated(prices[, .(item_id, store_id, wm_yr_wk)])), 0)
check("Missing calendar dates", as.integer(max(calendar$date) - min(calendar$date)) + 1L - nrow(calendar), 0)
check("Missing or negative daily sales (all items)",
      sum(vapply(day_cols, function(x) sum(is.na(sales[[x]]) | sales[[x]] < 0), 0)), 0)
check("Missing or non-positive prices (all items)", prices[is.na(sell_price) | sell_price <= 0, .N], 0)

# Shape of the weekly table
n_series <- sum(N_PER_GROUP) * length(stores)
check("Full weeks", nrow(full_weeks), 277)
check("Days dropped in partial weeks", sum(partial_weeks$days), 2)
check("Rows (series x weeks)", nrow(saved), n_series * nrow(full_weeks))
check("Duplicate item-store-week rows", sum(duplicated(saved[c("item_id", "store_id", "wm_yr_wk")])), 0)
gaps <- saved |> group_by(item_id, store_id) |> arrange(week_start, .by_group = TRUE) |>
  summarise(bad = sum(diff(as.numeric(week_start)) != 7), .groups = "drop")
check("Series with a gap between weeks", sum(gaps$bad > 0), 0)

# Totals: re-add the raw daily columns without using the weekly code
raw_rows <- sales[item_id %in% saved$item_id & store_id %in% saved$store_id]
raw_total <- sum(as.matrix(raw_rows[, ..day_cols]))
tail_days <- tail(day_cols, sum(partial_weeks$days))
tail_total <- sum(as.matrix(raw_rows[, ..tail_days]))
check("Units: weekly table + dropped days = raw file", sum(saved$units, na.rm = TRUE) + tail_total, raw_total)
by_series <- raw_rows[, .(raw = sum(as.matrix(.SD))), by = .(item_id, store_id), .SDcols = setdiff(day_cols, tail_days)] |>
  as_tibble() |>
  full_join(saved |> group_by(item_id, store_id) |> summarise(weekly = sum(units, na.rm = TRUE), .groups = "drop"),
            by = c("item_id", "store_id"))
check("Series whose total differs from the raw file", sum(is.na(by_series$raw) | is.na(by_series$weekly) | by_series$raw != by_series$weekly), 0)

# Launches and prices
check("Units sold before the first price record", sum(weekly$units_source[weekly$status == "pre_launch"]), 0)
check("Units blank only before launch", sum(is.na(saved$units) != (saved$status == "pre_launch")), 0)
check("Weeks with sales but no price", sum(saved$units > 0 & is.na(saved$sell_price), na.rm = TRUE), 0)
check("SNAP days outside 0 to 7", sum(!saved$snap_days %in% 0:7), 0)
one_series <- filter(saved, item_id == item_id[1], store_id == store_id[1])
check("Event days in the full weeks", sum(one_series$event_days),
      sold_days[wm_yr_wk %in% full_weeks$wm_yr_wk & !is.na(event_name_1) & event_name_1 != "", .N])

live <- filter(saved, status != "pre_launch")
first_sale <- live |> group_by(item_id, store_id) |>
  summarise(lag = if (any(units > 0)) which(units > 0)[1] - 1L else NA_integer_, .groups = "drop")
note("Series launched after the first week", n_distinct(filter(saved, status == "pre_launch")[c("item_id", "store_id")]))
note("Pre-launch rows set to missing", sum(saved$status == "pre_launch"))
note("Rows after launch with no price", sum(saved$status == "no_price"))
note("Series whose first sale came over 4 weeks after the first price", sum(first_sale$lag > 4 | is.na(first_sale$lag)))
note("Share of on-sale weeks with zero units", scales::percent(mean(live$units == 0), 0.1))

# Items a planner should look at: long zero runs and big price moves
run_max <- function(x) { r <- rle(x); if (any(r$values)) max(r$lengths[r$values]) else 0L }
series <- live |> group_by(item_id, dept_id, volume_group, store_id) |> arrange(week_start, .by_group = TRUE) |>
  summarise(first_week = min(week_start), weeks_on_sale = n(), avg_units = mean(units), max_units = max(units),
            zero_week_share = mean(units == 0), longest_zero_run = run_max(units == 0),
            zero_weeks_at_end = { r <- rle(units == 0); if (tail(r$values, 1)) tail(r$lengths, 1) else 0L },
            min_price = min(sell_price, na.rm = TRUE), max_price = max(sell_price, na.rm = TRUE),
            price_changes = sum(diff(sell_price[!is.na(sell_price)]) != 0),
            biggest_price_move = {
              p <- sell_price[!is.na(sell_price)]
              if (length(p) > 1) max(abs(diff(p) / head(p, -1))) else 0
            }, .groups = "drop")
note("Series with a zero run of 8+ weeks", sum(series$longest_zero_run >= 8))
note("Series with 8+ zero weeks at the end", sum(series$zero_weeks_at_end >= 8))
note("Series where price never changes", sum(series$price_changes == 0))
note("Series with a week-to-week price move over 50%", sum(series$biggest_price_move > 0.5))

checks <- bind_rows(checks)
write_csv(checks, file.path(OUT_DIR, "quality_checks.csv"), na = "")
write_csv(series, file.path(OUT_DIR, "series_summary.csv"))
options(width = 160)
print(as.data.frame(checks), right = FALSE)
cat("\nFailed checks:", sum(checks$result == "FAIL"), "\n")
