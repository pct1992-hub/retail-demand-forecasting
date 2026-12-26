# Score the model chosen in 10_choose_model.R on the three open test starts.
# The fourth start stays locked.

source("R/09_model_functions.R")
options(width = 170, dplyr.summarise.inform = FALSE)
pick <- read_csv(file.path(OUT_DIR, "chosen_model.csv"), show_col_types = FALSE)
x <- load_inputs(); gh <- gap_history(x$foods); n <- length(x$weeks)
starts <- n - HORIZON * (N_STARTS:1) + 1; locked <- max(starts); open_starts <- setdiff(starts, locked)

compare <- unique(c(pick$model, "arima_plain_d0", "arima_own_d0", "ets", "drop_price", "drop_snap", "drop_holidays"))
out <- run_all(expand_grid(name = compare, s = open_starts), x, gh)
stopifnot(max(out$t) < locked)
saveRDS(out, file.path(OUT_DIR, "runs_test.rds"))
runs <- bind_rows(out, readRDS(file.path(OUT_DIR, "runs_tuning.rds")) |> filter(model %in% compare))

facts <- read_csv(file.path(OUT_DIR, "weekly.csv"), show_col_types = FALSE, col_types = cols(events = "c", event_types = "c")) |>
  transmute(item_id, store_id, dept_id, state_id, volume_group, week_start, price = sell_price, actual = units, long_gap = zero_run_weeks >= LONG_GAP_WEEKS)
blend_of <- \(m, b) if (m == "ets") 1 else b
ours <- runs |> mutate(w = map_dbl(model, blend_of, b = pick$blend), point = pmax(median + w * (mean - median), 0), middle = pmax(median, 0)) |>
  transmute(item_id, store_id, start, week_start, weeks_ahead, model, open_gap, point, middle, rate, forecast = point * rate, lower = pmax(lower, 0) * rate, upper = upper * rate)
main <- filter(ours, model == pick$model)
variants <- bind_rows(mutate(main, model = "driver_model"), filter(ours, model != pick$model),
                      mutate(main, model = "no_gap_rule", forecast = point), mutate(main, model = "no_bias_fix", forecast = middle * rate))
base <- bind_rows(
  read_csv(file.path(OUT_DIR, "baseline_forecasts.csv"), show_col_types = FALSE) |> select(item_id, store_id, start_week, week_start, model, forecast),
  read_csv(file.path(OUT_DIR, "tuning_baselines.csv"), show_col_types = FALSE)) |>
  mutate(start = match(start_week, x$weeks), weeks_ahead = match(week_start, x$weeks) - start + 1L) |> select(-start_week)
all <- bind_rows(variants, base) |> left_join(facts, by = c("item_id", "store_id", "week_start"), relationship = "many-to-one") |>
  filter(!is.na(actual)) |> mutate(period = if_else(start %in% open_starts, "test year", "year before"))
all <- all |> semi_join(filter(all, model == "driver_model"), by = c("item_id", "store_id", "start", "week_start"))
test <- filter(all, period == "test year")
stopifnot(all(tapply(count(all, period, model)$n, count(all, period, model)$period, n_distinct) == 1))   # same rows for every model

sc <- function(d) summarise(d, wape = sum(abs(forecast - actual)) / sum(actual), bias = sum(forecast - actual) / sum(actual), rows = n()) |> ungroup()
lev <- function(d, level, ...) d |> group_by(period, model, ..., start, week_start) |> summarise(forecast = sum(forecast), actual = sum(actual)) |>
  group_by(period, model) |> sc() |> mutate(cut = "level", value = level)
by <- function(d, cut, v) d |> group_by(period, model, value = as.character({{ v }})) |> sc() |> mutate(cut = cut)
seg <- read_csv(file.path(OUT_DIR, "segments.csv"), show_col_types = FALSE) |> select(item_id, store_id, variability_group, intermittent)
all <- left_join(all, seg, by = c("item_id", "store_id"), relationship = "many-to-one")
in_gap <- filter(all, model == "driver_model", open_gap > 0) |> distinct(item_id, store_id, start)
accuracy <- bind_rows(
  lev(all, "1 item-store", item_id, store_id), lev(all, "2 item", item_id), lev(all, "3 store", store_id), lev(all, "4 state", state_id), lev(all, "5 department", dept_id), lev(all, "6 total"),
  by(filter(all, !long_gap), "without long gaps", "item-store"), by(all, "volume", volume_group), by(all, "variability", variability_group), by(all, "intermittent", intermittent),
  by(all, "weeks ahead", if_else(weeks_ahead <= 4, "1-4", "5-12")), by(all, "start", x$weeks[start]),
  by(semi_join(all, in_gap, by = c("item_id", "store_id", "start")), "gap open at start", "item-store")) |>
  group_by(period, cut, value) |> mutate(fva = wape[model == "last_year"] - wape, vs_moving_avg = wape[model == "moving_avg"] - wape) |> ungroup()
write_csv(accuracy, file.path(OUT_DIR, "model_accuracy.csv"))
write_csv(filter(test, model %in% c("driver_model", "moving_avg", "last_year")), file.path(OUT_DIR, "model_forecasts.csv"))

pct <- \(v) round(100 * v, 1); show <- c("last_year", "moving_avg", "ets", "driver_model")
cat("Model:", pick$model, "| blend:", pick$blend, "\n\nTEST YEAR: WAPE\n")
accuracy |> filter(period == "test year", model %in% show) |> select(cut, value, model, wape) |> mutate(wape = pct(wape)) |> pivot_wider(names_from = model, values_from = wape) |> as.data.frame() |> print()
cat("\nTEST YEAR: bias\n"); accuracy |> filter(period == "test year", cut %in% c("volume", "start") | value == "1 item-store", period == "test year", model %in% show) |> select(cut, value, model, bias) |> mutate(bias = pct(bias)) |> pivot_wider(names_from = model, values_from = bias) |> as.data.frame() |> print()
cat("\nWHAT EACH PART ADDS (WAPE, item-store and total)\n"); accuracy |> filter(cut == "level", value %in% c("1 item-store", "6 total"), !model %in% c("ets", "last_year", "moving_avg")) |>
  transmute(model, period, value, wape = pct(wape), bias = pct(bias)) |> pivot_wider(names_from = c(period, value), values_from = c(wape, bias)) |> select(-contains("bias_year before_6"), -contains("bias_test year_6")) |> as.data.frame() |> print()

# Is each gain bigger than luck of the draw? Redraw the items 5,000 times.
per_item <- test |> group_by(item_id, model) |> summarise(e = sum(abs(forecast - actual)), a = sum(actual)) |> ungroup() |> pivot_wider(names_from = model, values_from = e)
others <- setdiff(names(per_item), c("item_id", "a", "driver_model")); G <- as.matrix(per_item[others]) - per_item$driver_model
set.seed(SAMPLE_SEED); boot <- replicate(5000, {i <- sample(nrow(G), replace = TRUE); colSums(G[i, ]) / sum(per_item$a[i])})
ci <- tibble(gain_over = others, gain = colSums(G) / sum(per_item$a), low = apply(boot, 1, quantile, .025), high = apply(boot, 1, quantile, .975))
write_csv(ci, file.path(OUT_DIR, "model_gain_range.csv"))
cat("\nGAIN of the chosen model in WAPE points, 95% range across item draws\n"); print(as.data.frame(ci |> mutate(across(-gain_over, \(v) round(100 * v, 2)))))
cat("Items where it beats the moving average:", sum(per_item$driver_model < per_item$moving_avg), "of", nrow(per_item), "| largest item's share of error:", pct(max(per_item$driver_model) / sum(per_item$driver_model)), "\n")
dm <- filter(test, model == "driver_model", !is.na(lower)); cat("80% range held the actual:", pct(mean(dm$actual >= dm$lower & dm$actual <= dm$upper)), "% | below:", pct(mean(dm$actual < dm$lower)), " above:", pct(mean(dm$actual > dm$upper)), "\n")

# Leakage: scramble all sales from the start week on, including the all-Foods data. Nothing may
# move. Checked on 60 series, because each series is modeled on its own.
s <- open_starts[1]; set.seed(1); i <- sort(sample(nrow(x$keys), 60)); sub <- x; sub$keys <- x$keys[i, ]; sub$units <- x$units[i, ]; sub$price <- x$price[i, ]
y <- sub; late <- s:n; y$units[, late] <- 9999; y$foods[, late] <- 9999; y$store_total <- map(y$store_total, \(v) replace(v, late, 1e6))
cols <- c("item_id", "store_id", "t", "median", "mean", "rate"); a <- filter(out, model == pick$model, start == s) |> semi_join(x$keys[i, ], by = c("item_id", "store_id")) |> arrange(item_id, store_id, t)
b <- suppressWarnings(run_candidate(s, pick$model, y, gap_history(y$foods))) |> arrange(item_id, store_id, t)
same <- isTRUE(all.equal(as.data.frame(a[cols]), as.data.frame(b[cols])))
y$units[, s - 1] <- 9999; d <- suppressWarnings(run_candidate(s, pick$model, y, gh)) |> arrange(item_id, store_id, t)
detects <- !isTRUE(all.equal(a$median, d$median))
hand <- filter(test, model == "driver_model"); w <- sum(abs(hand$forecast - hand$actual)) / sum(hand$actual)
cat("Leakage check:", if (same) "PASS" else "FAIL", "| test can detect a change:", if (detects) "PASS" else "FAIL", "| WAPE by hand:", pct(w), "\n")
if (!same || !detects) stop("Leakage check failed")
