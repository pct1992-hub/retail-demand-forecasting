# Compare the candidates on the year before the test year, then test the fix for low
# forecasts there too. No test-year sales are used.

source("R/09_model_functions.R")
options(width = 170, dplyr.summarise.inform = FALSE)
x <- load_inputs(); gh <- gap_history(x$foods); n <- length(x$weeks)
tune_starts <- n - HORIZON * (N_STARTS:1) + 1 - 52
stopifnot(max(tune_starts) + HORIZON - 1 <= n - HOLDOUT_WEEKS)

explain <- c("drop_price", "drop_snap", "drop_holidays")   # scored for explanation only, in step 11
jobs <- expand_grid(name = c(CANDIDATES, explain), s = tune_starts)
# The runs take several minutes. M5_REUSE=1 rescores saved runs when only the scoring changed.
# M5_RERUN="a,b" reruns only the named models and keeps the rest.
saved <- file.path(OUT_DIR, "runs_tuning.rds")
rerun <- strsplit(Sys.getenv("M5_RERUN"), ",")[[1]]
if (Sys.getenv("M5_REUSE") == "1") out <- readRDS(saved) else if (length(rerun)) {
  out <- bind_rows(filter(readRDS(saved), !model %in% rerun), run_all(filter(jobs, name %in% rerun), x, gh)); saveRDS(out, saved)
} else {
  time <- system.time(out <- run_all(jobs, x, gh)); cat("Seconds:", round(time[["elapsed"]]), "\n")
  saveRDS(out, saved)
}
stopifnot(!anyNA(out$mean), !anyNA(out$median), !anyNA(out$rate))
cat("Failed fits:", nrow(distinct(filter(out, failed), item_id, store_id, start, model)), "of", nrow(distinct(out, item_id, store_id, start, model)),
    "| open gaps at a start:", nrow(distinct(filter(out, open_gap > 0), item_id, store_id, start)), "\n")

actual <- tibble(item_id = rep(x$keys$item_id, n), store_id = rep(x$keys$store_id, n), t = rep(seq_len(n), each = nrow(x$keys)), actual = as.vector(x$units)) |> filter(!is.na(actual))
score_all <- function(d) {
  a <- d |> summarise(rows = n(), wape = sum(abs(forecast - actual)) / sum(actual), bias = sum(forecast - actual) / sum(actual))
  b <- d |> group_by(start, t, .add = TRUE) |> summarise(f = sum(forecast), a = sum(actual)) |> group_by(across(all_of(group_vars(d)))) |> summarise(total_wape = sum(abs(f - a)) / sum(a))
  left_join(a, b, by = group_vars(d)) |> ungroup()
}
long <- out |> filter(model %in% CANDIDATES) |> pivot_longer(c(mean, median), names_to = "point", values_to = "f") |>
  filter(!(grepl("^(ma_|ets)", model) & point == "median")) |> crossing(gap_rule = c(FALSE, TRUE)) |>
  mutate(forecast = pmax(f, 0) * if_else(gap_rule, rate, 1)) |> inner_join(actual, by = c("item_id", "store_id", "t"))
base <- read_csv(file.path(OUT_DIR, "tuning_baselines.csv"), show_col_types = FALSE) |>
  mutate(t = match(week_start, x$weeks), start = match(start_week, x$weeks), point = "-", gap_rule = FALSE) |>
  semi_join(distinct(long, item_id, store_id, start, t), by = c("item_id", "store_id", "start", "t")) |> inner_join(actual, by = c("item_id", "store_id", "t"))
scores <- bind_rows(long, base) |> group_by(model, point, gap_rule) |> score_all() |> arrange(wape)
stopifnot(n_distinct(scores$rows) == 1)
write_csv(scores, file.path(OUT_DIR, "model_choice.csv"))
pct <- \(v) round(100 * v, 1); print(as.data.frame(scores |> mutate(across(c(wape, bias, total_wape), pct))))
pick <- scores |> filter(!model %in% c("last_year", "moving_avg"), wape <= min(wape) + TIE_POINTS) |> slice_min(total_wape, n = 1, with_ties = FALSE)

# Fix for low forecasts: blend the middle and average forecasts of the chosen model
blends <- out |> filter(model == pick$model) |> crossing(blend = BLENDS) |>
  mutate(forecast = pmax(median + blend * (mean - median), 0) * if (pick$gap_rule) rate else 1) |>
  inner_join(actual, by = c("item_id", "store_id", "t")) |> group_by(blend) |> score_all()
chosen <- blends |> filter(wape <= wape[blend == 0] + MAX_WAPE_COST) |> slice_min(abs(bias), n = 1, with_ties = FALSE)
write_csv(blends, file.path(OUT_DIR, "blend_choice.csv"))
write_csv(tibble(model = pick$model, gap_rule = pick$gap_rule, blend = if (pick$model == "ets" | startsWith(pick$model, "ma_")) 1 else chosen$blend), file.path(OUT_DIR, "chosen_model.csv"))
cat("\nBLENDS (0 = middle forecast, 1 = average forecast)\n"); print(as.data.frame(blends |> mutate(across(c(wape, bias, total_wape), pct))))
cat("Chosen:", pick$model, "| gap rule:", pick$gap_rule, "| blend:", chosen$blend, "\n")
