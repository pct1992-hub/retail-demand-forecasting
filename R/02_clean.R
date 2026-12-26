# Load the raw files, choose the test set, and build one row per item, store and week.

source("R/00_config.R")
dir.create(OUT_DIR, recursive = TRUE, showWarnings = FALSE)

# 1. Load and confirm columns ------------------------------------------------
sales    <- fread(file.path(RAW_DIR, SALES_FILE))
prices   <- fread(file.path(RAW_DIR, PRICES_FILE))
calendar <- fread(file.path(RAW_DIR, CALENDAR_FILE), na.strings = c("", "NA"))
calendar[, date := as.IDate(date)]

need <- function(dt, cols, name) {
  gone <- setdiff(cols, names(dt))
  if (length(gone)) stop(name, " is missing: ", paste(gone, collapse = ", "))
}
id_cols <- c("item_id", "dept_id", "cat_id", "store_id", "state_id")
need(sales, id_cols, SALES_FILE)
need(prices, c("store_id", "item_id", "wm_yr_wk", "sell_price"), PRICES_FILE)
need(calendar, c("date", "wm_yr_wk", "d", "event_name_1", "event_type_1", "event_name_2",
                 "event_type_2", "snap_CA", "snap_TX", "snap_WI"), CALENDAR_FILE)

day_cols <- grep("^d_[0-9]+$", names(sales), value = TRUE)
stopifnot(identical(day_cols, paste0("d_", seq_along(day_cols))),
          all(day_cols %in% calendar$d), !anyDuplicated(calendar$d))

file_summary <- tibble(file = c(SALES_FILE, PRICES_FILE, CALENDAR_FILE),
                       rows = c(nrow(sales), nrow(prices), nrow(calendar)),
                       columns = c(ncol(sales), ncol(prices), ncol(calendar)))
print(file_summary)

# 2. Week table: keep only full 7-day weeks ----------------------------------
sold_days <- calendar[match(day_cols, d)]
weeks <- as_tibble(sold_days) |>
  group_by(wm_yr_wk) |>
  summarise(week_start = min(date), week_end = max(date), days = n(), .groups = "drop") |>
  arrange(week_start)
partial_weeks <- filter(weeks, days != 7)
full_weeks    <- filter(weeks, days == 7)
select_weeks  <- head(full_weeks$wm_yr_wk, nrow(full_weeks) - HOLDOUT_WEEKS)
cat("Full weeks:", nrow(full_weeks), "| partial weeks dropped:", nrow(partial_weeks),
    "| choosing items on data through", format(max(full_weeks$week_end[full_weeks$wm_yr_wk %in% select_weeks])), "\n")

# 3. Choose stores and items, using only weeks before the holdout year -------
cat_sales <- sales[cat_id == CATEGORY]
select_days <- sold_days[wm_yr_wk %in% select_weeks, d]
cat_sales[, select_units := rowSums(as.matrix(.SD)), .SDcols = select_days]

# One store per state: the one closest to its state's average volume in this category
store_choice <- as_tibble(cat_sales) |>
  group_by(state_id, store_id) |>
  summarise(units = sum(select_units), .groups = "drop") |>
  group_by(state_id) |>
  mutate(state_average = mean(units), gap = abs(units - state_average),
         chosen = gap == min(gap)) |>
  ungroup()
stopifnot(sum(store_choice$chosen) == n_distinct(store_choice$state_id))
stores <- if (SCALE == "full") sort(store_choice$store_id) else store_choice$store_id[store_choice$chosen]

# Item volume = average units per store per week on sale, across all stores.
# A price record means the item was on sale in that store that week.
on_sale <- prices[item_id %in% cat_sales$item_id & wm_yr_wk %in% select_weeks,
                  .(weeks_on_sale = .N, stores_on_sale = uniqueN(store_id),
                    in_test_stores = all(stores %in% store_id)), by = item_id]
item_pool <- cat_sales[, .(units = sum(select_units)), by = .(item_id, dept_id)] |>
  as_tibble() |>
  left_join(as_tibble(on_sale), by = "item_id") |>
  filter(!is.na(weeks_on_sale)) |>
  mutate(avg_weekly_units = units / weeks_on_sale)

# Three equal groups by volume, from every Foods item. Each item gets a random rank in
# its group, and we take the first ones that the three test stores all sold. The larger
# version can use the same ranks. An earlier rule kept only items sold in all 10 stores,
# but that removed most of FOODS_2 (many of its items are missing from one store).
set.seed(SAMPLE_SEED, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
ranked_items <- item_pool |>
  arrange(avg_weekly_units, item_id) |>
  mutate(volume_group = c("low", "medium", "high")[ntile(row_number(), 3)]) |>
  arrange(item_id) |>
  mutate(random_number = runif(n())) |>
  group_by(volume_group) |>
  mutate(random_rank = rank(random_number)) |>
  ungroup()
items <- ranked_items |>
  filter(SCALE == "full" | in_test_stores) |>   # the full version also keeps items some stores launched late
  group_by(volume_group) |>
  arrange(random_rank, .by_group = TRUE) |>
  filter(row_number() <= N_PER_GROUP[volume_group]) |>
  ungroup() |>
  mutate(volume_group = factor(volume_group, c("high", "medium", "low"))) |>
  arrange(volume_group, random_rank) |>
  select(item_id, dept_id, volume_group, avg_weekly_units, random_rank)
stopifnot(nrow(items) == sum(N_PER_GROUP))

# 4. Daily to weekly ---------------------------------------------------------
daily <- cat_sales[item_id %in% items$item_id & store_id %in% stores,
                   c(id_cols, day_cols), with = FALSE] |>
  melt(id.vars = id_cols, measure.vars = day_cols, variable.name = "d",
       value.name = "units", variable.factor = FALSE) |>
  as_tibble() |>
  left_join(as_tibble(sold_days)[, c("d", "date", "wm_yr_wk", "snap_CA", "snap_TX", "snap_WI")],
            by = "d", relationship = "many-to-one") |>
  mutate(snap = case_when(state_id == "CA" ~ snap_CA, state_id == "TX" ~ snap_TX,
                          state_id == "WI" ~ snap_WI))

events <- as_tibble(sold_days) |>
  select(date, wm_yr_wk, event_name_1, event_type_1, event_name_2, event_type_2) |>
  pivot_longer(starts_with("event_"), names_to = c(".value", "slot"),
               names_pattern = "event_(name|type)_(.)") |>
  filter(!is.na(name), name != "") |>
  arrange(date, slot) |>
  group_by(wm_yr_wk) |>
  summarise(events = paste(name, collapse = "; "),
            event_types = paste(sort(unique(type)), collapse = "; "),
            event_days = n_distinct(date), .groups = "drop")

launch <- as_tibble(prices[item_id %in% items$item_id & store_id %in% stores,
                           .(launch_week = min(wm_yr_wk)), by = .(item_id, store_id)])

weekly <- daily |>
  filter(wm_yr_wk %in% full_weeks$wm_yr_wk) |>
  group_by(across(all_of(id_cols)), wm_yr_wk) |>
  summarise(units_source = sum(units), days_with_sales = sum(units > 0),
            snap_days = sum(snap), .groups = "drop") |>
  left_join(select(full_weeks, wm_yr_wk, week_start, week_end), by = "wm_yr_wk",
            relationship = "many-to-one") |>
  left_join(as_tibble(prices), by = c("item_id", "store_id", "wm_yr_wk"),
            relationship = "one-to-one", unmatched = "drop") |>
  left_join(launch, by = c("item_id", "store_id"), relationship = "many-to-one") |>
  left_join(events, by = "wm_yr_wk", relationship = "many-to-one") |>
  left_join(select(items, item_id, volume_group), by = "item_id", relationship = "many-to-one") |>
  mutate(
    status = case_when(wm_yr_wk < launch_week ~ "pre_launch",
                       is.na(sell_price) ~ "no_price",
                       TRUE ~ "on_sale"),
    # Before launch there was nothing to buy, so units are missing, not zero
    units = if_else(status == "pre_launch", NA_integer_, as.integer(units_source)),
    revenue = units * sell_price,
    event_days = coalesce(event_days, 0L)
  ) |>
  arrange(item_id, store_id, week_start) |>
  # Length of the run of zero-sales weeks this row belongs to (0 if it sold anything).
  # It looks ahead, so use it to inspect the data, never as a model input.
  group_by(item_id, store_id) |>
  mutate(run = consecutive_id(status == "on_sale" & units_source == 0)) |>
  group_by(item_id, store_id, run) |>
  mutate(zero_run_weeks = if_else(status == "on_sale" & units_source == 0, n(), 0L)) |>
  ungroup() |>
  select(item_id, dept_id, volume_group, store_id, state_id, wm_yr_wk, week_start, week_end,
         status, units, sell_price, revenue, days_with_sales, zero_run_weeks, snap_days,
         event_days, events, event_types, units_source)

# 5. Save --------------------------------------------------------------------
write_csv(select(weekly, -units_source), file.path(OUT_DIR, "weekly.csv"), na = "")
write_csv(items, file.path(OUT_DIR, "items.csv"))
write_csv(store_choice, file.path(OUT_DIR, "store_choice.csv"))
write_csv(file_summary, file.path(OUT_DIR, "raw_file_summary.csv"))
cat("Weekly rows:", nrow(weekly), "| items:", n_distinct(weekly$item_id),
    "| stores:", paste(stores, collapse = ", "), "\n")
