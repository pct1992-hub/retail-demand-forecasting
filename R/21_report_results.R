# Writes the small tables the report reads, to report/results/. Totals and averages only,
# with no item-level units or prices, so these files can be published.
# Reads saved forecasts and never changes them.

source("R/00_config.R")
stopifnot(SCALE == "full")
RES <- "report/results"; dir.create(RES, showWarnings = FALSE, recursive = TRUE)
MODELS <- c(final = "Final Forecast", ets = "ETS", driver = "Driver Model", moving_avg = "Moving Average", last_year = "Same Week Last Year")
YEAR_BEFORE <- "Year before the test"; SEEN <- "Test year, already seen"; CLEAN <- "Clean test"
weeks <- fread(file.path(OUT_DIR, "weekly.csv"), select = c("week_start", "units", "status", "zero_run_weeks"))
all_weeks <- sort(unique(weeks$week_start))

past <- as.data.table(readRDS(file.path(OUT_DIR, "final_rehearsal.rds")))[, period := YEAR_BEFORE]
test <- as.data.table(readRDS(file.path(OUT_DIR, "final_test.rds")))[, period := fifelse(start == max(start), CLEAN, SEEN)]
d <- rbind(past, test)[, start_week := all_weeks[start]]
stopifnot(uniqueN(d$start) == 8, !anyNA(d$actual), !anyNA(d$final))
long <- melt(d, measure.vars = names(MODELS), variable.name = "m", value.name = "forecast")[, model := MODELS[as.character(m)]]

# Accuracy at every level, for each period
LEVELS <- list("Total" = character(), "State" = "state_id", "Store" = "store_id", "Department" = "dept_id",
               "Department in Store" = c("store_id", "dept_id"), "Item" = "item_id", "Item in Store" = c("item_id", "store_id"))
levels <- rbindlist(lapply(names(LEVELS), \(l) long[, .(f = sum(forecast), a = sum(actual)), by = c("period", "model", "start", "t", LEVELS[[l]])][
  , .(level = l, wape = sum(abs(f - a)) / sum(a), bias = sum(f - a) / sum(a)), .(period, model)]))

# Total by start date, to show which way each forecast ran
starts <- long[, .(f = sum(forecast), a = sum(actual)), .(period, start_week, model, t)][, .(total_wape = sum(abs(f - a)) / sum(a), bias = sum(f - a) / sum(a)), .(period, start_week, model)]
starts <- merge(starts, long[, .(item_store_wape = sum(abs(forecast - actual)) / sum(actual)), .(period, start_week, model)], by = c("period", "start_week", "model"))

# Groups on the clean test, items in stores
clean <- long[period == CLEAN]
grp <- \(by, type) clean[, .(wape = sum(abs(forecast - actual)) / sum(actual), units = sum(actual)), by = c("model", by)][, .(type = type, group = get(by), model, wape, units)]
groups <- rbind(grp("volume_group", "Volume"), grp("ahead", "Weeks ahead"), grp("dept_id", "Department"))

# Gain over each benchmark, with a 95% range from drawing the 150 items again and again
gain <- rbindlist(lapply(unique(d$period), \(p) rbindlist(lapply(c("moving_avg", "ets", "last_year"), \(b) {
  x <- d[period == p, .(a = sum(actual), g = sum(abs(get(b) - actual) - abs(final - actual))), keyby = item_id]
  set.seed(SAMPLE_SEED); r <- replicate(5000, {i <- sample(nrow(x), replace = TRUE); sum(x$g[i]) / sum(x$a[i])})
  data.table(period = p, against = MODELS[b], gain = sum(x$g) / sum(x$a), low = quantile(r, .025), high = quantile(r, .975))
}))))

held <- d[, .(held = mean(actual >= lower & actual <= upper), below = mean(actual < lower), above = mean(actual > upper)), period]

# Misses over the 12 weeks: how concentrated they are, and how many have a likely driver
ex <- fread("data/processed/dashboard/exceptions.csv")[test_set == "Clean test"][order(-abs(miss_units))]
ex[, share := cumsum(abs(miss_units)) / sum(abs(miss_units))]
drivers <- ex[, .(rows = .N, missed_units = sum(abs(miss_units))), likely_driver][, share := missed_units / sum(missed_units)][order(-share)]

# Methods compared on the year before, and what each part of the driver model added
options_tried <- fread(file.path(OUT_DIR, "final_round_options.csv"))
small <- fread("data/processed/small/model_accuracy.csv")[period == "test year" & cut == "level" & grepl("item-store$", value)]
full  <- fread(file.path(OUT_DIR, "model_accuracy.csv"))[period == "test year" & cut == "level" & grepl("item-store$", value)]
parts <- fread(file.path(OUT_DIR, "model_gain_range.csv"))
sizes <- rbind(small[, .(items = 20L, model, wape)], full[, .(items = 150L, model, wape)])[model %in% c("driver_model", "ets", "moving_avg", "last_year")]

qc <- fread(file.path(OUT_DIR, "quality_checks.csv"))
seg <- fread(file.path(OUT_DIR, "segments.csv")); noise <- fread(file.path(OUT_DIR, "diagnosis_noise.csv")); gaps <- fread(file.path(OUT_DIR, "diagnosis_gaps.csv"))
dd <- fread(file.path(OUT_DIR, "diagnosis_drivers.csv"))[model == "moving_avg"]
pick <- \(dt, ...) { x <- dt[...]; stopifnot(nrow(x) == 1); x }
one <- \(name, value) data.table(name = name, value = as.numeric(value))
facts <- rbind(
  one("series", nrow(seg)), one("weeks", length(all_weeks)), one("clean_units", d[period == CLEAN, sum(actual)]), one("clean_rows", d[period == CLEAN, .N]),
  one("clean_series", uniqueN(d[period == CLEAN, .(item_id, store_id)])),
  one("zero_share", weeks[status == "on_sale", mean(units == 0)]), one("series_long_gap", qc[check == "Series with a zero run of 8+ weeks", as.numeric(found)]),
  one("checks_passed", qc[result == "PASS", .N]), one("checks_failed", qc[!result %in% c("PASS", "INFO"), .N]),
  one("ma_error", noise[period == "test year", moving_avg]), one("known_average", noise[period == "test year", known_average]), one("random_floor", noise[period == "test year", poisson_floor]),
  one("gap_share_test", pick(gaps, period == "test year" & model == "moving_avg" & hit == TRUE)$error_share), one("gap_share_before", pick(gaps, period == "year before" & model == "moving_avg" & hit == TRUE)$error_share),
  one("snap5_bias_test", pick(dd, driver == "SNAP week (5 to 7 days)" & period == "test year" & hit == TRUE)$bias), one("snap0_bias_test", pick(dd, driver == "No SNAP days" & period == "test year" & hit == TRUE)$bias),
  one("snap5_bias_before", pick(dd, driver == "SNAP week (5 to 7 days)" & period == "year before" & hit == TRUE)$bias), one("snap0_bias_before", pick(dd, driver == "No SNAP days" & period == "year before" & hit == TRUE)$bias),
  one("price_rows_test", dd[period == "test year" & hit == TRUE & grepl("^Price", driver), sum(share_of_rows)]),
  one("gap_rule_gain", parts[gain_over == "no_gap_rule", gain]), one("snap_gain", parts[gain_over == "drop_snap", gain]), one("price_gain", parts[gain_over == "drop_price", gain]), one("holiday_gain", parts[gain_over == "drop_holidays", gain]),
  one("top100_share", ex$share[100]), one("rows_for_half", which(ex$share >= .5)[1]), one("exception_rows", nrow(ex)), one("driver_share", drivers[likely_driver != "No visible cause", sum(share)]),
  one("low_units", ex[miss_units < 0, -sum(miss_units)]), one("high_units", ex[miss_units > 0, sum(miss_units)]))

out <- list(levels = levels, starts = starts, groups = groups, gain = gain, held = held, drivers = drivers, options = options_tried, sizes = sizes, facts = facts)
for (f in names(out)) fwrite(out[[f]], file.path(RES, paste0(f, ".csv")))

# --- checks ---
saved <- fread(file.path(OUT_DIR, "final_test_scores.csv")); saved[, `:=`(level = c("1 total" = "Total", "2 state" = "State", "3 store" = "Store", "4 department" = "Department", "5 item" = "Item", "6 item-store" = "Item in Store")[level],
  period = fifelse(grepl("CLEAN", set), CLEAN, SEEN), model = MODELS[model])]
cmp <- merge(saved[, .(period, level, model, saved = wape)], levels, by = c("period", "level", "model"))
item_cols <- unlist(lapply(out, names)); item_ids <- unlist(lapply(out, \(x) grepl("FOODS_[0-9]_[0-9]{3}", unlist(x))))
stopifnot("scores match the saved test" = nrow(cmp) == 60 && max(abs(cmp$saved - cmp$wape)) < 1e-9, "no item-level data" = !"item_id" %in% item_cols && !any(item_ids), "no blanks" = !any(vapply(out[names(out) != "options"], anyNA, TRUE)))
cat("PASS: scores match the saved test, and no item-level data was written\n")
print(gain[, lapply(.SD, \(v) if (is.numeric(v)) round(100 * v, 2) else v)]); print(facts); print(drivers); print(held); print(sizes)
