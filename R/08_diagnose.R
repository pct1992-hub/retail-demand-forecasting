# Where do the baselines miss? Tag each forecast week with possible drivers, then compare
# the error inside and outside each tag. Tags show association, not proof of cause.
#
# Every comparison is run on two separate years: the open test starts, and the same seasons
# one year earlier. A pattern that shows up in only one of them is weak evidence.

source("R/06_baselines.R")

PRICE_MOVE <- 0.05   # a price at least 5% different from the reference price
LEVEL_MOVE <- 0.25   # recent sales at least 25% different from the same weeks a year ago

week_no <- tibble(week_start = weeks, t = seq_len(n_weeks))
facts <- weekly |>
  left_join(week_no, by = "week_start") |>
  transmute(item_id, store_id, t, units, price = sell_price, snap_days, events,
            gap = zero_run_weeks >= LONG_GAP_WEEKS)
launch_t <- facts |> filter(!is.na(units)) |> group_by(item_id, store_id) |> summarise(launch_t = min(t))

# What each baseline leaned on, known at the start date
start_facts <- function(s) {
  recent <- facts |> filter(t >= s - MA_WINDOW, t < s, !is.na(units)) |>
    group_by(item_id, store_id) |>
    summarise(recent_price = mean(price), recent_zero_weeks = sum(units == 0), recent_weeks = n())
  level <- facts |> group_by(item_id, store_id) |>
    summarise(now = mean(units[t >= s - 13 & t < s]), then = mean(units[t >= s - 65 & t < s - 52]))
  recent |> left_join(level, by = c("item_id", "store_id")) |>
    left_join(launch_t, by = c("item_id", "store_id")) |>
    mutate(start_week = weeks[s], level_change = now / then - 1, weeks_since_launch = s - launch_t)
}

tag <- function(starts, period) {
  run_baselines(units, starts, MA_WINDOW) |>
    filter(!is.nan(forecast)) |>
    left_join(week_no, by = "week_start") |>
    left_join(facts, by = c("item_id", "store_id", "t")) |>
    left_join(transmute(facts, item_id, store_id, t = t + 52L, price_then = price, snap_then = snap_days, gap_then = gap),
              by = c("item_id", "store_id", "t")) |>
    left_join(map(starts, start_facts) |> list_rbind(), by = c("item_id", "store_id", "start_week")) |>
    mutate(period = period, error = forecast - units,
           ref_price = if_else(model == "last_year" & !used_fallback, price_then, recent_price),
           price_move = price / ref_price - 1)
}
tagged <- bind_rows(tag(tune_starts, "year before"), tag(open_starts, "test year"))
stopifnot(!anyNA(tagged$units), !anyNA(tagged$error), !anyNA(tagged$price_move))

# Each driver is a yes/no split of the same rows
drivers <- list(
  "Item is in a long gap now"              = \(d) d$gap,
  "Last year's week was in a long gap"     = \(d) d$model == "last_year" & coalesce(d$gap_then, FALSE),
  "No sales in the average's window"      = \(d) d$recent_zero_weeks == d$recent_weeks,
  "Price 5%+ below reference"              = \(d) d$price_move <= -PRICE_MOVE,
  "Price 5%+ above reference"              = \(d) d$price_move >= PRICE_MOVE,
  "Recent sales up 25%+ on last year"      = \(d) coalesce(d$level_change >= LEVEL_MOVE, FALSE),
  "Recent sales down 25%+ on last year"    = \(d) coalesce(d$level_change <= -LEVEL_MOVE, FALSE),
  "Launched under a year before start"     = \(d) d$weeks_since_launch < 52,
  "SNAP week (5 to 7 days)"                = \(d) d$snap_days >= 5,
  "No SNAP days"                           = \(d) d$snap_days == 0,
  "Week has any calendar event"            = \(d) !is.na(d$events)
)
measure <- function(d) summarise(d, rows = n(), units = sum(units), abs_error = sum(abs(error)), signed = sum(error))
driver_table <- imap(drivers, function(f, name) {
  tagged |> mutate(driver = name, hit = f(tagged)) |> group_by(driver, period, model, hit) |> measure()
}) |> list_rbind() |>
  group_by(driver, period, model) |>
  mutate(share_of_rows = rows / sum(rows), share_of_units = units / sum(units), share_of_error = abs_error / sum(abs_error),
         wape = abs_error / units, bias = signed / units) |>
  ungroup()
write_csv(driver_table, file.path(OUT_DIR, "diagnosis_drivers.csv"))

pct <- function(x) round(100 * x, 1)
cat("\nDRIVERS\n")
driver_table |> select(driver, period, model, hit, rows, share_of_units, share_of_error, wape, bias) |>
  pivot_wider(names_from = hit, values_from = c(rows, share_of_units, share_of_error, wape, bias)) |>
  transmute(driver, model, period, rows = rows_TRUE, units_share = pct(share_of_units_TRUE), error_share = pct(share_of_error_TRUE),
            wape_in = pct(wape_TRUE), wape_out = pct(wape_FALSE), bias_in = pct(bias_TRUE), bias_out = pct(bias_FALSE)) |>
  arrange(match(driver, names(drivers)), model, period) |> as.data.frame() |> print()

# Named holidays: total units in the week against the average of the 4 weeks before it.
# This uses all Foods sales in each test store, all years before the locked weeks.
raw <- fread(file.path(RAW_DIR, SALES_FILE))[cat_id == CATEGORY & store_id %in% unique(weekly$store_id)]
day_cols <- grep("^d_", names(raw), value = TRUE)
cal <- fread(file.path(RAW_DIR, CALENDAR_FILE))[match(day_cols, d)]
store_week <- raw[, lapply(.SD, sum), by = store_id, .SDcols = day_cols] |>
  melt(id.vars = "store_id", variable.name = "d", value.name = "units", variable.factor = FALSE) |>
  merge(cal[, .(d, wm_yr_wk)], by = "d")
store_week <- store_week[, .(units = sum(units)), by = .(store_id, wm_yr_wk)] |> as_tibble() |>
  inner_join(distinct(weekly, store_id, wm_yr_wk, week_start, snap_days, events), by = c("store_id", "wm_yr_wk")) |>
  arrange(store_id, week_start) |> group_by(store_id) |>
  mutate(before = (lag(units, 1) + lag(units, 2) + lag(units, 3) + lag(units, 4)) / 4, lift = units / before - 1) |>
  ungroup() |> filter(week_start < weeks[locked], !is.na(lift))
named <- c("SuperBowl", "ValentinesDay", "Easter", "Mother's day", "MemorialDay", "IndependenceDay", "LaborDay",
           "Halloween", "Thanksgiving", "Christmas", "NewYear")
holidays <- map(named, function(h) {
  store_week |> filter(map_lgl(strsplit(coalesce(events, ""), "; "), \(e) h %in% e)) |>
    summarise(event = h, weeks = n_distinct(week_start), median_lift = median(lift), low = min(lift), high = max(lift),
              share_up = mean(lift > 0))
}) |> list_rbind()
plain <- store_week |> filter(is.na(events)) |> summarise(event = "(no event)", weeks = n_distinct(week_start), median_lift = median(lift),
                                                          low = quantile(lift, .1), high = quantile(lift, .9), share_up = mean(lift > 0))
snap <- store_week |> group_by(store_id, snap_days) |> summarise(weeks = n(), median_lift = median(lift)) |> ungroup()
write_csv(bind_rows(holidays, plain), file.path(OUT_DIR, "diagnosis_holidays.csv"))
write_csv(snap, file.path(OUT_DIR, "diagnosis_snap.csv"))
cat("\nHOLIDAYS, all Foods, by store-week\n"); print(as.data.frame(bind_rows(holidays, plain) |> mutate(across(median_lift:share_up, pct))))
cat("\nSNAP DAYS, all Foods\n"); print(as.data.frame(snap |> mutate(median_lift = pct(median_lift)) |> pivot_wider(names_from = store_id, values_from = c(weeks, median_lift))))

# Noise floor: even a forecast that knew each series' true average for the 12 weeks would
# miss. If sales were pure random counts (Poisson) around that average, this is its WAPE.
expected_abs <- function(mu) if (mu == 0) 0 else 2 * mu * dpois(floor(mu), mu)
noise <- tagged |> filter(model == "moving_avg") |> group_by(period, item_id, store_id, start_week) |>
  mutate(mu = mean(units)) |> ungroup() |> mutate(e = map_dbl(mu, expected_abs)) |>
  group_by(period) |> summarise(poisson_floor = sum(e) / sum(units), known_average = sum(abs(units - mu)) / sum(units),
                                moving_avg = sum(abs(error)) / sum(units))
write_csv(noise, file.path(OUT_DIR, "diagnosis_noise.csv"))
cat("\nNOISE\n"); print(as.data.frame(noise |> mutate(across(-period, pct))))

# Concentration: how few series make up most of the error
conc <- tagged |> filter(period == "test year", model == "moving_avg") |> group_by(item_id, store_id) |>
  summarise(e = sum(abs(error)), bias_units = sum(error)) |> ungroup() |> arrange(desc(e)) |> mutate(cum = cumsum(e) / sum(e))
cat("\nSeries needed for half the error:", which(conc$cum >= .5)[1], "of", nrow(conc), "\n"); print(as.data.frame(head(conc, 8)))

# Everything tied to a long gap, counted once: a gap now, a gap a year ago (last_year only),
# or no sales in the weeks the moving average uses.
gap_related <- tagged |>
  mutate(hit = gap | (model == "last_year" & coalesce(gap_then, FALSE)) | recent_zero_weeks == recent_weeks) |>
  group_by(period, model, hit) |> measure() |>
  group_by(period, model) |>
  mutate(error_share = abs_error / sum(abs_error), row_share = rows / sum(rows), wape = abs_error / units) |> ungroup()
write_csv(gap_related, file.path(OUT_DIR, "diagnosis_gaps.csv"))
cat("\nGAP-RELATED, counted once\n"); print(as.data.frame(gap_related |> mutate(across(error_share:wape, pct))))

items_err <- tagged |> filter(model == "moving_avg") |> group_by(period, item_id) |> summarise(e = sum(abs(error))) |>
  mutate(share = pct(e / sum(e))) |> slice_max(e, n = 3) |> ungroup()
cat("\nTOP ITEMS by share of moving-average error\n"); print(as.data.frame(items_err))

# Holidays and SNAP overlap (Halloween falls at month end, when SNAP days are zero), so
# estimate both together. SNAP days also overlap with early-month paydays, which we can't see.
fit_data <- store_week |> mutate(log_lift = log(units / before), snap = factor(paste(store_id, pmin(snap_days, 5))))
for (h in named) fit_data[[make.names(h)]] <- as.integer(map_lgl(strsplit(coalesce(fit_data$events, ""), "; "), \(e) h %in% e))
fit <- lm(reformulate(c("snap", make.names(named)), "log_lift"), fit_data)
by_year <- map(2012:2015, \(y) coef(lm(formula(fit), filter(fit_data, lubridate::year(week_start) != y)))[make.names(named)]) |> do.call(what = rbind)
adj <- tibble(event = named, effect = exp(coef(fit)[make.names(named)]) - 1,
              low_drop_year = exp(apply(by_year, 2, min)) - 1, high_drop_year = exp(apply(by_year, 2, max)) - 1)
write_csv(adj, file.path(OUT_DIR, "diagnosis_holidays_adjusted.csv"))
cat("\nHOLIDAY EFFECT after allowing for SNAP days (range when any one year is left out)\n"); print(as.data.frame(adj |> mutate(across(-event, pct))))

stopifnot(
  all.equal(sum(filter(gap_related, period == "test year", model == "moving_avg")$abs_error) /
              sum(filter(gap_related, period == "test year", model == "moving_avg")$units),
            filter(accuracy, level == "item-store", scope == "all weeks", cut == "all", model == "moving_avg")$wape),
  max(tagged$week_start) < weeks[locked], max(store_week$week_start) < weeks[locked],
  all(abs(tapply(driver_table$share_of_error, paste(driver_table$driver, driver_table$period, driver_table$model), sum) - 1) < 1e-9))
cat("\nDiagnosis checks passed: totals match the baseline scores, and no locked weeks are used.\n")
