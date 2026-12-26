# Two baselines, forecast 12 weeks ahead from several start dates and scored the same way.
#   last_year:  units in the same week last year (52 weeks back, so holidays line up)
#   moving_avg: average of the most recent weeks, held flat for 12 weeks
# Every later model has to beat these.

source("R/00_config.R")
options(dplyr.summarise.inform = FALSE, width = 170)
weekly <- read_csv(file.path(OUT_DIR, "weekly.csv"), show_col_types = FALSE,
                   col_types = cols(events = "c", event_types = "c")) |>
  arrange(item_id, store_id, week_start)
segments <- read_csv(file.path(OUT_DIR, "segments.csv"), show_col_types = FALSE)

weeks <- sort(unique(weekly$week_start)); n_weeks <- length(weeks)
keys  <- distinct(weekly, item_id, store_id)
# Rows are series, columns are weeks. Weeks before launch are NA.
units <- matrix(weekly$units, nrow = nrow(keys), byrow = TRUE)
stopifnot(ncol(units) == n_weeks, identical(weekly$week_start, rep(weeks, nrow(keys))))

# Start dates ----------------------------------------------------------------
test_starts <- n_weeks - HORIZON * (N_STARTS:1) + 1
locked      <- max(test_starts)                 # not scored until the method is settled
open_starts <- setdiff(test_starts, locked)
tune_starts <- test_starts - 52                 # the same seasons, one year earlier
stopifnot(max(tune_starts) + HORIZON - 1 <= n_weeks - HOLDOUT_WEEKS)

# Forecast functions: each sees only the columns before the start week --------
moving_avg <- function(past, window) {
  avg <- rowMeans(past[, max(1, ncol(past) - window + 1):ncol(past), drop = FALSE], na.rm = TRUE)
  matrix(avg, nrow(past), HORIZON)
}
last_year <- function(past, window) {
  f <- past[, ncol(past) - 52 + seq_len(HORIZON), drop = FALSE]
  missing <- is.na(f)                           # not on sale a year ago
  f[missing] <- moving_avg(past, window)[missing]
  list(forecast = f, fallback = missing)
}
as_rows <- function(m, start, model, fallback = FALSE) {
  tibble(item_id = rep(keys$item_id, HORIZON), store_id = rep(keys$store_id, HORIZON),
         start_week = weeks[start], week_start = rep(weeks[start + seq_len(HORIZON) - 1], each = nrow(keys)),
         weeks_ahead = rep(seq_len(HORIZON), each = nrow(keys)), model = model,
         forecast = as.vector(m), used_fallback = rep_len(as.vector(fallback), length(m)))
}
run_baselines <- function(units, starts, window) {
  map(starts, function(s) {
    past <- units[, seq_len(s - 1), drop = FALSE]
    ly <- last_year(past, window)
    bind_rows(as_rows(ly$forecast, s, "last_year", ly$fallback),
              as_rows(moving_avg(past, window), s, "moving_avg"))
  }) |> list_rbind()
}

# Scores ---------------------------------------------------------------------
actuals <- weekly |>
  transmute(item_id, store_id, dept_id, week_start, sell_price, actual = units,
            long_gap = zero_run_weeks >= LONG_GAP_WEEKS)
score <- function(d) summarise(d, wape = sum(abs(forecast - actual)) / sum(actual),
                               bias = sum(forecast - actual) / sum(actual),
                               actual_units = sum(actual), rows = n())
add_fva <- function(d, by) {   # points of error removed compared with last_year
  base <- filter(d, model == "last_year")
  d |> left_join(select(base, all_of(by), base_wape = wape), by = by) |>
    mutate(accuracy = 1 - wape, fva = base_wape - wape) |> select(-base_wape)
}

# 1. Choose the moving-average window on the year before the test year --------
window_scores <- map(c(4, 8, 13, 26, 52), function(w) {
  run_baselines(units, tune_starts, w) |>
    filter(model == "moving_avg", !is.nan(forecast)) |>
    inner_join(filter(actuals, !is.na(actual)), by = c("item_id", "store_id", "week_start")) |>
    score() |> mutate(window = w, .before = 1)
}) |> list_rbind()
MA_WINDOW <- window_scores$window[which.min(window_scores$wape)]
cat("Tuning start weeks:", format(weeks[tune_starts]), "\n"); print(window_scores)
cat("Chosen window:", MA_WINDOW, "weeks\n\n")

# 2. Forecast the open start dates --------------------------------------------
# An item not yet on sale in a store at the start date has no history, so it gets no forecast
forecasts <- run_baselines(units, open_starts, MA_WINDOW) |> filter(!is.nan(forecast)) |>
  left_join(actuals, by = c("item_id", "store_id", "week_start"), relationship = "many-to-one") |>
  left_join(select(segments, item_id, store_id, state_id, volume_group, variability_group,
                   intermittent, short_history), by = c("item_id", "store_id"), relationship = "many-to-one") |>
  mutate(ahead_group = if_else(weeks_ahead <= 4, "weeks 1-4", "weeks 5-12"))
stopifnot(!anyNA(forecasts$forecast), !anyNA(forecasts$actual), !anyNA(forecasts$volume_group),
          n_distinct(count(forecasts, model)$n) == 1)
not_yet <- sum(map_dbl(open_starts, \(s) sum(units[rowSums(!is.na(units[, 1:(s - 1)])) == 0, s:(s + HORIZON - 1)], na.rm = TRUE)))
cat("Units sold by items that launched after a start date (not scored):", not_yet, "vs scored", sum(forecasts$actual) / 2, "\n")

# 3. Accuracy tables -----------------------------------------------------------
cut_by <- function(d, cut, value) d |> group_by(cut = cut, value = as.character({{ value }}), model) |> score() |> ungroup()
item_store <- function(d, scope) bind_rows(
  cut_by(d, "all", "all"), cut_by(d, "volume", volume_group), cut_by(d, "variability", variability_group),
  cut_by(d, "intermittent", intermittent), cut_by(d, "short history", short_history),
  cut_by(d, "weeks ahead", ahead_group), cut_by(d, "start week", start_week)
) |> mutate(level = "item-store", scope = scope, .before = 1)

roll_up <- function(level, ...) forecasts |>
  group_by(..., start_week, week_start, model) |>
  summarise(forecast = sum(forecast), actual = sum(actual)) |>
  group_by(cut = "all", value = "all", model) |> score() |> ungroup() |>
  mutate(level = level, scope = "all weeks", .before = 1)

accuracy <- bind_rows(
  item_store(forecasts, "all weeks"),
  item_store(filter(forecasts, !long_gap), "without long gaps"),
  roll_up("item", item_id), roll_up("store", store_id), roll_up("department", dept_id), roll_up("total")
) |> add_fva(c("level", "scope", "cut", "value")) |>
  select(level, scope, cut, value, model, accuracy, wape, bias, fva, actual_units, rows)

write_csv(forecasts, file.path(OUT_DIR, "baseline_forecasts.csv"))
write_csv(accuracy, file.path(OUT_DIR, "baseline_accuracy.csv"))
write_csv(window_scores, file.path(OUT_DIR, "moving_average_windows.csv"))

cat("Open start weeks:", format(weeks[open_starts]), "| locked:", format(weeks[locked]), "\n")
print(as.data.frame(accuracy |> mutate(across(c(accuracy, wape, bias, fva), \(x) round(100 * x, 1)))))

# Tuning-year baselines, so model options can be compared with them on the same rows
run_baselines(units, tune_starts, MA_WINDOW) |> filter(!is.nan(forecast)) |>
  select(item_id, store_id, start_week, week_start, model, forecast) |>
  write_csv(file.path(OUT_DIR, "tuning_baselines.csv"))
