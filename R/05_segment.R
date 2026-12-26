# Group the item-store series by volume, variability and intermittent demand.
# Uses only weeks before the final 52, so no test data shapes the segments.

source("R/00_config.R")
weekly <- read_csv(file.path(OUT_DIR, "weekly.csv"), show_col_types = FALSE,
                   col_types = cols(events = "c", event_types = "c"))
all_weeks  <- sort(unique(weekly$week_start))
test_start <- all_weeks[length(all_weeks) - HOLDOUT_WEEKS + 1]

history <- weekly |>
  filter(status == "on_sale", week_start < test_start) |>
  arrange(item_id, store_id, week_start) |>
  group_by(item_id, store_id) |>
  # Recount zero runs inside the history, so a run that continues later isn't seen in full
  mutate(run = consecutive_id(units == 0)) |>
  group_by(item_id, store_id, run) |>
  mutate(long_gap = units == 0 & n() >= LONG_GAP_WEEKS) |>
  ungroup()

segments <- history |>
  group_by(item_id, dept_id, volume_group, store_id, state_id) |>
  summarise(
    weeks_of_history = n(),
    long_gap_weeks   = sum(long_gap),
    avg_units        = mean(units[!long_gap]),
    # Variability and gaps between sales are measured on normal weeks only.
    # Otherwise one long gap would make a steady seller look erratic.
    cv  = sd(units[!long_gap]) / avg_units,
    adi = sum(!long_gap) / sum(units[!long_gap] > 0),  # average weeks between weeks with a sale
    cv2_when_sold = (sd(units[units > 0]) / mean(units[units > 0]))^2,
    .groups = "drop"
  ) |>
  mutate(
    variability_group = case_when(is.na(cv) | weeks_of_history < 13 ~ "too new", cv < 0.5 ~ "X (steady)", cv < 1 ~ "Y (variable)", TRUE ~ "Z (erratic)"),
    intermittent  = adi >= 1.32,   # Syntetos-Boylan cutoff
    had_long_gap  = long_gap_weeks > 0,
    short_history = weeks_of_history < 52,
    volume_group  = factor(volume_group, c("high", "medium", "low"))
  ) |>
  arrange(volume_group, item_id, store_id)

# Series that launch during the final 52 weeks have no history to segment
segments <- distinct(weekly, item_id, dept_id, volume_group, store_id, state_id) |>
  left_join(select(segments, -dept_id, -volume_group, -state_id), by = c("item_id", "store_id")) |>
  mutate(variability_group = coalesce(variability_group, "too new"), weeks_of_history = coalesce(weeks_of_history, 0L),
         short_history = coalesce(short_history, TRUE), intermittent = coalesce(intermittent, FALSE), had_long_gap = coalesce(had_long_gap, FALSE),
         volume_group = factor(volume_group, c("high", "medium", "low")))
stopifnot(nrow(segments) == n_distinct(paste(weekly$item_id, weekly$store_id)), !anyNA(segments$volume_group))
write_csv(segments, file.path(OUT_DIR, "segments.csv"))

options(width = 150)
cat("Segments use weeks before", format(test_start), "\n")
print(count(segments, volume_group, variability_group) |> pivot_wider(names_from = variability_group, values_from = n, values_fill = 0))
print(segments |> group_by(volume_group) |>
        summarise(series = n(), intermittent = sum(intermittent), had_long_gap = sum(had_long_gap), short_history = sum(short_history)))
