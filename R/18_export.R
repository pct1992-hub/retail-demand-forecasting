# Writes the four dashboard files to data/processed/dashboard/. Layouts: report/export_layouts.md.
# Reads saved forecasts and never changes them.

source("R/00_config.R")
stopifnot(SCALE == "full")
EXPORT_DIR <- "data/processed/dashboard"; dir.create(EXPORT_DIR, showWarnings = FALSE)
MODELS <- c(final = "Final forecast", ets = "ETS", driver = "Driver model", moving_avg = "Moving average", last_year = "Same week last year")
CLEAN <- "Clean test"; SEEN <- "Seen during development"

w <- fread(file.path(OUT_DIR, "weekly.csv"), na.strings = "")
weeks <- sort(unique(w$week_start)); w[, t := match(week_start, weeks)]
seg <- fread(file.path(OUT_DIR, "segments.csv"))
prep <- function(file) {
  d <- as.data.table(readRDS(file.path(OUT_DIR, file)))
  d <- merge(d, w[, .(item_id, store_id, t, price = sell_price, long_gap = zero_run_weeks >= LONG_GAP_WEEKS)], by = c("item_id", "store_id", "t"))
  d[, `:=`(start_week = weeks[start], week_start = weeks[t], weeks_ahead = t - start + 1L, test_set = fifelse(start == max(start), CLEAN, SEEN))]
}
d <- prep("final_test.rds"); past <- prep("final_rehearsal.rds")
stopifnot(nrow(d) == nrow(readRDS(file.path(OUT_DIR, "final_test.rds"))), !anyNA(d$price), !anyNA(d$long_gap))

# --- forecasts.csv: every level, added up from item-store ---
LEVELS <- list(total = character(), state = "state_id", store = c("state_id", "store_id"), department = "dept_id",
               "store-department" = c("state_id", "store_id", "dept_id"), item = c("dept_id", "item_id"), "item-store" = c("state_id", "store_id", "dept_id", "item_id"))
add_up <- function(d, level) d[, c(lapply(.SD, sum), .(actual = sum(actual), actual_dollars = sum(actual * price)),
                                   setNames(lapply(names(MODELS), \(m) sum(get(m) * price)), paste0(names(MODELS), "_dollars"))),
                               by = c("test_set", "start_week", "week_start", "weeks_ahead", "ahead", LEVELS[[level]]), .SDcols = names(MODELS)][, level := level]
# 80% range. Item-store uses the frozen widths. Other levels use the same formula, with widths
# from the misses of the year before the test. Items are split by volume group.
vol <- unique(seg[, .(item_id, volume_group)])
width_group <- function(x, level) if (level == "item") vol$volume_group[match(x$item_id, vol$item_id)] else "all"
frozen <- fread(file.path(OUT_DIR, "range_widths.csv"))
wide <- rbindlist(lapply(names(LEVELS), function(l) {
  x <- add_up(d, l)
  if (l == "item-store") { x[, g := vol$volume_group[match(item_id, vol$item_id)]]; wd <- frozen[, .(g = volume_group, ahead, lo, hi)] }
  else { x[, g := width_group(x, l)]; p <- add_up(past, l); p[, g := width_group(p, l)]; p[, z := (actual - final) / sqrt(final + 1)]
         wd <- p[, .(lo = quantile(z, .1), hi = quantile(z, .9)), .(g, ahead)] }
  x <- merge(x, wd, by = c("g", "ahead"))
  x[, `:=`(lower = pmax(0, final + lo * sqrt(final + 1)), upper = final + hi * sqrt(final + 1))][, c("g", "lo", "hi") := NULL]
}), fill = TRUE)
# Ranges for sums were too narrow on the test year (total held 42% to 53%, state 56% to 62%, store and
# department 68% to 72%, target 80%), so they are left blank instead of shown as if they were reliable.
RANGE_LEVELS <- c("store-department", "item", "item-store"); wide[!level %in% RANGE_LEVELS, `:=`(lower = NA_real_, upper = NA_real_)]
for (col in c("state_id", "store_id", "dept_id", "item_id")) wide[is.na(get(col)), (col) := "All"]
id <- c("test_set", "start_week", "week_start", "weeks_ahead", "level", "state_id", "store_id", "dept_id", "item_id")
forecasts <- rbindlist(lapply(names(MODELS), function(m) wide[, c(mget(id), .(model = MODELS[[m]], forecast_units = get(m),
  lower_units = if (m == "final") lower else NA_real_, upper_units = if (m == "final") upper else NA_real_, actual_units = actual,
  forecast_dollars = get(paste0(m, "_dollars")), actual_dollars = actual_dollars))]))
forecasts <- merge(forecasts, d[, .(week_start, start_week, store_id, item_id, price)], by = c("week_start", "start_week", "store_id", "item_id"), all.x = TRUE)
forecasts[, item_store := fifelse(level == "item-store", paste(item_id, store_id), "All")]
setcolorder(forecasts, c(id, "item_store", "model")); setorderv(forecasts, c("level", "state_id", "store_id", "dept_id", "item_id", "model", "week_start"))

# --- accuracy.csv ---
score <- function(x, by) {
  a <- melt(x, measure.vars = names(MODELS), variable.name = "m", value.name = "f")
  a <- a[, .(actual_units = sum(actual), abs_miss_units = sum(abs(f - actual)), net_miss_units = sum(f - actual)), by = c("test_set", "m", by)]
  a[, `:=`(wape = abs_miss_units / actual_units, bias = net_miss_units / actual_units)][, accuracy := 1 - wape]
  a[, fva := wape[m == "last_year"] - wape, by = c("test_set", by)][, model := MODELS[as.character(m)]][, m := NULL]
}
by_ahead <- function(x, by = character()) rbind(score(x, by)[, weeks_ahead_group := "All"], score(x, c("ahead", by))[, weeks_ahead_group := ahead][, ahead := NULL])
bottom <- merge(d, seg[, .(item_id, store_id, variability_group, intermittent = fifelse(intermittent, "Intermittent", "Regular"))], by = c("item_id", "store_id"))
SEGMENTS <- c("Volume group" = "volume_group", "Variability group" = "variability_group", "Intermittent" = "intermittent", Department = "dept_id", State = "state_id", Store = "store_id")
accuracy <- rbind(
  rbindlist(lapply(names(LEVELS), \(l) by_ahead(wide[level == l])[, `:=`(level = l, segment_type = "All", segment = "All")])),
  rbindlist(lapply(names(SEGMENTS), \(s) by_ahead(bottom, SEGMENTS[[s]])[, `:=`(level = "item-store", segment_type = s, segment = as.character(get(SEGMENTS[[s]])))][, (SEGMENTS[[s]]) := NULL])),
  by_ahead(bottom[long_gap == FALSE])[, `:=`(level = "item-store", segment_type = "Long gaps left out", segment = "All")])
setcolorder(accuracy, c("test_set", "level", "segment_type", "segment", "weeks_ahead_group", "model", "wape", "accuracy", "bias", "fva"))

# --- items.csv: one row per item in each store ---
items <- seg[, .(item_store = paste(item_id, store_id), item_id, store_id, state_id, dept_id, volume_group, variability_group, intermittent, had_long_gap, weeks_of_history)]

# --- exceptions.csv: one row per item, store and 12-week test, with one likely driver ---
PRICE_MOVE <- 0.05; TREND <- 0.25; NEW_WEEKS <- 52; GAP <- 4
launch <- w[!is.na(units), .(launch_t = min(t)), .(item_id, store_id)]
before <- rbindlist(lapply(unique(d$start), function(s) w[!is.na(units) & t < s & t >= s - 26, .(start = s, price_before = mean(sell_price[t >= s - 13]),
  recent = mean(units[t >= s - 13]), earlier = mean(units[t < s - 13]), quiet = all(units[t >= s - GAP] == 0)), .(item_id, store_id)]))
longest_zero <- \(u) { r <- rle(u == 0); max(c(0L, r$lengths[r$values])) }
setorder(d, item_id, store_id, start, t)
ex <- d[, .(actual_units = sum(actual), forecast_units = sum(final), lower = sum(actual < lower), upper = sum(actual > upper), abs_miss_units = sum(abs(final - actual)),
            miss_dollars = sum((final - actual) * price), price_now = mean(price), zero_run = longest_zero(actual)), .(test_set, start, start_week, item_id, store_id, state_id, dept_id)]
ex <- merge(merge(ex, before, by = c("item_id", "store_id", "start"), all.x = TRUE), launch, by = c("item_id", "store_id"))
stopifnot(nrow(ex) == uniqueN(d[, .(item_id, store_id, start)]), !anyNA(ex$price_before))
ex[, `:=`(miss_units = forecast_units - actual_units, price_change = price_now / price_before - 1, trend = recent / earlier - 1, weeks_outside_range = lower + upper)]
ex[, over := miss_units > 0]
# No holiday rule: it was tried, and it mostly tagged small misses (14.5% of rows, 1.8% of the largest).
# First rule that fits wins. Each must point the same way as the miss.
RULES <- ex[, .(
  "Stopped selling"          = over & zero_run >= GAP & !quiet,
  "Came back after a gap"    = !over & quiet,
  "New item"                 = start - launch_t < NEW_WEEKS,
  "Price change"             = (over & price_change >= PRICE_MOVE) | (!over & price_change <= -PRICE_MOVE),
  "Trend before the start"   = fcoalesce((over & trend <= -TREND) | (!over & trend >= TREND), FALSE))]
ex[, likely_driver := fcoalesce(names(RULES)[max.col(cbind(as.matrix(RULES) + 0, 0.5), "first")], "No visible cause")]
setorder(ex, start, -abs_miss_units); ex[, rank := frank(-abs(miss_units), ties.method = "first"), start]
exceptions <- ex[, .(test_set, start_week, end_week = start_week + 77L, rank, item_store = paste(item_id, store_id), item_id, store_id, state_id, dept_id, actual_units, forecast_units,
  miss_units, direction = fifelse(over, "Over", "Under"), abs_miss_units, miss_dollars, weeks_outside_range, price_change, likely_driver)][order(start_week, rank)]

out <- list(forecasts = forecasts, accuracy = accuracy, items = items, exceptions = exceptions)
for (f in names(out)) {
  x <- copy(out[[f]]); num <- names(x)[vapply(x, is.double, TRUE) & !vapply(x, inherits, TRUE, "Date") & !vapply(x, inherits, TRUE, "IDate")]
  x[, (num) := lapply(.SD, round, 4), .SDcols = num]; fwrite(x, file.path(EXPORT_DIR, paste0(f, ".csv")))
}

# --- checks, on the files as written ---
F <- fread(file.path(EXPORT_DIR, "forecasts.csv")); A <- fread(file.path(EXPORT_DIR, "accuracy.csv")); X <- fread(file.path(EXPORT_DIR, "exceptions.csv")); I <- fread(file.path(EXPORT_DIR, "items.csv"))
saved <- fread(file.path(OUT_DIR, "final_test_scores.csv"))[, `:=`(level = sub("^\\d ", "", level), test_set = fifelse(grepl("CLEAN", set), CLEAN, SEEN), model = MODELS[model])]
cmp <- merge(saved[, .(test_set, level, model, saved = wape)], A[segment_type == "All" & weeks_ahead_group == "All"], by = c("test_set", "level", "model"))
stopifnot(
  "one row per key"      = !anyDuplicated(F[, c(id, "model"), with = FALSE]) && !anyDuplicated(X[, .(item_id, store_id, start_week)]) && !anyDuplicated(I$item_store),
  "scores match"         = nrow(cmp) == 60 && max(abs(cmp$saved - cmp$wape)) < 1e-4,
  "levels add up"        = F[model == MODELS["final"], .(u = sum(forecast_units), a = sum(actual_units), v = sum(actual_dollars)), .(level)][, max(abs(u / u[1] - 1), abs(a / a[1] - 1), abs(v / v[1] - 1))] < 1e-6,
  "exceptions add up"    = abs(X[, sum(miss_units)] - F[level == "item-store" & model == MODELS["final"], sum(forecast_units - actual_units)]) < 1,
  "exceptions in items"  = all(X$item_store %in% I$item_store), "no blanks" = !anyNA(X), "range in order" = F[model == MODELS["final"] & level %in% RANGE_LEVELS, all(lower_units <= upper_units)])
cat("PASS: 7 export checks\n")
print(rbindlist(lapply(names(out), \(f) data.table(file = f, rows = nrow(out[[f]]), columns = ncol(out[[f]]), MB = round(file.size(file.path(EXPORT_DIR, paste0(f, ".csv"))) / 1e6, 1)))))
cat("\nRANGE HELD, % of weeks (target 80)\n")
print(dcast(F[model == MODELS["final"] & level %in% RANGE_LEVELS, .(held = round(100 * mean(actual_units >= lower_units & actual_units <= upper_units), 1)), .(level, test_set)], level ~ test_set, value.var = "held"))
cat("\nLIKELY DRIVERS: share of all rows against share of the 100 largest misses in each test\n")
print(X[, .(rows = .N, share_all = round(100 * .N / nrow(X), 1), top100 = sum(rank <= 100), share_top = round(100 * sum(rank <= 100) / 400, 1), miss_units = round(sum(abs(miss_units)))), likely_driver][order(-top100)])
cat("\nClean test, top 100\n"); print(X[test_set == CLEAN & rank <= 100, .N, .(likely_driver, direction)][order(-N)])
print(X[test_set == CLEAN & rank <= 12, .(rank, item_id, store_id, actual_units, forecast_units, miss_units, price_change, weeks_outside_range, likely_driver)])
cat("\nItems whose variability group differs by store:", I[variability_group != "too new", uniqueN(variability_group), item_id][V1 > 1, .N], "of", uniqueN(I$item_id), "\n")
