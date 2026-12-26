# Checks the locked February 2016 result. Reads the saved forecasts, never changes them.

source("R/09_model_functions.R")
library(data.table, exclude = c("between", "first", "last", "transpose"))
d <- as.data.table(readRDS(file.path(OUT_DIR, "final_test.rds"))); d <- d[start == max(start)]; s <- max(d$start)
w <- fread(file.path(OUT_DIR, "weekly.csv")); w[, t := match(week_start, sort(unique(week_start)))][, units := as.numeric(units)]
key <- c("item_id", "store_id", "t")

# 1. Rebuild the simple forecasts, the average and the scores from the weekly table.
m <- merge(d, w[, .(item_id, store_id, t, u = units)], by = key)
m <- merge(m, w[t >= s - 13 & t < s, .(ma = mean(units, na.rm = TRUE)), .(item_id, store_id)], by = key[1:2])
m <- merge(m, w[, .(item_id, store_id, t = t + 52L, ly = units)], by = key, all.x = TRUE)[is.na(ly), ly := ma]
gaps <- m[, c(sales = max(abs(u - actual)), moving_avg = max(abs(ma - moving_avg)), last_year = max(abs(ly - last_year)), average = max(abs((driver + ets + ma) / 3 - final)))]
cat("Largest differences:\n"); print(gaps); stopifnot(nrow(m) == nrow(d), gaps < 1e-8)
saved <- read_csv(file.path(OUT_DIR, "final_test_scores.csv"), show_col_types = FALSE) |> filter(grepl("CLEAN", set), level == "6 item-store")
stopifnot(abs(m[, sum(abs((driver + ets + ma) / 3 - u)) / sum(u)] - saved$wape[saved$model == "final"]) < 1e-8,
          abs(m[, sum(abs(ly - u)) / sum(u)] - saved$wape[saved$model == "last_year"]) < 1e-8)

# 2. Leakage: blank the test weeks, forecast again, and expect the same numbers.
x <- load_inputs(); late <- s:length(x$weeks)
x$units[, late] <- NA; x$foods[, late] <- NA; x$store_total <- map(x$store_total, \(v) replace(v, late, NA))
r <- as.data.table(run_all(expand_grid(name = c("driver_signed", "ets"), s = s), x, gap_history(x$foods)))
z <- merge(d, r[model == "driver_signed", .(item_id, store_id, t, a = pmax(median, 0) * rate)], by = key)
z <- merge(z, r[model == "ets", .(item_id, store_id, t, b = pmax(mean, 0) * rate)], by = key)
stopifnot(nrow(z) == nrow(d), z[, max(abs(a - driver), abs(b - ets))] < 1e-8)
cat("PASS: scores rebuilt, and no test-week sales reached the forecasts\n")
