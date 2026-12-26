# Last round of choices, made only on the year before the test. Writes the frozen method.
#
# Decision rule, fixed before running:
#   1. Each option with a middle and an average forecast gets the blend with the smallest bias,
#      as long as item-store WAPE is within one point of its middle forecast (same as step 10).
#   2. Lowest item-store WAPE wins. Within half a point, the lower total WAPE wins.
#   3. The moving average can win too. If nothing beats it, it is the method.
#   4. Reconciliation: lowest average WAPE across levels; within half a point, the simpler one.

source("R/12_reconcile_functions.R")
options(width = 170, dplyr.summarise.inform = FALSE)
x <- load_inputs(); gh <- gap_history(x$foods); n <- length(x$weeks)
starts <- n - HORIZON * (N_STARTS:1) + 1; tune_starts <- starts - 52; first_test <- min(starts)
stopifnot(max(tune_starts) + HORIZON - 1 <= n - HOLDOUT_WEEKS)
# Blank out everything from the test year on, so this script cannot use it even by mistake
x$units[, (n - HOLDOUT_WEEKS + 1):n] <- NA; x$foods[, (n - HOLDOUT_WEEKS + 1):n] <- NA
x$store_total <- map(x$store_total, \(v) replace(v, (n - HOLDOUT_WEEKS + 1):n, NA))

saved <- file.path(OUT_DIR, "runs_final_round.rds")
if (Sys.getenv("M5_REUSE") == "1") new <- readRDS(saved) else { new <- run_all(expand_grid(name = c("driver_signed", "snap_only"), s = tune_starts), x, gh); saveRDS(new, saved) }
old <- readRDS(file.path(OUT_DIR, "runs_tuning.rds")) |> filter(model %in% c("arima_own_d0", "arima_plain_d0", "ets"))
runs <- bind_rows(new, old); stopifnot(!anyNA(runs$median), !anyNA(runs$mean), max(runs$t) <= n - HOLDOUT_WEEKS)
key <- c("item_id", "store_id", "start", "t")
actual <- tibble(item_id = rep(x$keys$item_id, n), store_id = rep(x$keys$store_id, n), t = rep(seq_len(n), each = nrow(x$keys)), actual = as.vector(x$units)) |> filter(!is.na(actual))
ma <- read_csv(file.path(OUT_DIR, "tuning_baselines.csv"), show_col_types = FALSE) |> filter(model == "moving_avg") |>
  transmute(item_id, store_id, start = match(start_week, x$weeks), t = match(week_start, x$weeks), ma = forecast)
ets <- runs |> filter(model == "ets") |> transmute(item_id, store_id, start, t, ets = pmax(mean, 0) * rate)

grid <- runs |> filter(model != "ets") |> crossing(blend = BLENDS) |>
  transmute(across(all_of(key)), option = model, blend, open_gap, forecast = pmax(median + blend * (mean - median), 0) * rate) |>
  left_join(ets, by = key) |> left_join(ma, by = key)
stopifnot(!anyNA(grid$ets), !anyNA(grid$ma))
options_all <- bind_rows(
  select(grid, -ets, -ma),
  grid |> filter(option == "driver_signed") |> mutate(option = "average_of_three", forecast = (forecast + ets + ma) / 3) |> select(-ets, -ma),
  ets |> transmute(across(all_of(key)), option = "ets", blend = NA, forecast = ets),
  ma |> transmute(across(all_of(key)), option = "moving_avg", blend = NA, forecast = ma)) |>
  inner_join(actual, by = c("item_id", "store_id", "t"))
score_all <- function(d) {
  a <- d |> summarise(rows = n(), wape = sum(abs(forecast - actual)) / sum(actual), bias = sum(forecast - actual) / sum(actual))
  b <- d |> group_by(start, t, .add = TRUE) |> summarise(f = sum(forecast), a = sum(actual)) |> group_by(across(all_of(group_vars(d)))) |> summarise(total_wape = sum(abs(f - a)) / sum(a))
  left_join(a, b, by = group_vars(d)) |> ungroup()
}
every <- options_all |> group_by(option, blend) |> score_all(); stopifnot(n_distinct(every$rows) == 1)
best_blend <- every |> group_by(option) |> filter(is.na(blend) | wape <= min(wape[blend == 0], Inf) + MAX_WAPE_COST) |> slice_min(abs(bias), n = 1, with_ties = FALSE) |> ungroup() |> arrange(wape)
win <- best_blend |> filter(wape <= min(wape) + TIE_POINTS) |> slice_min(total_wape, n = 1, with_ties = FALSE)
pct <- \(v) round(100 * v, 1)
cat("OPTIONS, each at its own blend\n"); print(as.data.frame(best_blend |> mutate(across(c(wape, bias, total_wape), pct)))); cat("Winner:", win$option, "| blend:", win$blend, "\n")
write_csv(every, file.path(OUT_DIR, "final_round_options.csv"))
final <- options_all |> filter(option == win$option, is.na(win$blend) | blend == win$blend)

cat("\nWINNER BY START (WAPE), against the moving average\n")
print(options_all |> filter(option == "moving_avg" | (option == win$option & (is.na(win$blend) | blend == win$blend))) |> group_by(option, start = x$weeks[start]) |> summarise(wape = pct(sum(abs(forecast - actual)) / sum(actual))) |> pivot_wider(names_from = start, values_from = wape) |> as.data.frame())
paired <- bind_rows(final |> mutate(who = "win"), options_all |> filter(option == "moving_avg") |> mutate(who = "ma"), options_all |> filter(option == "ets") |> mutate(who = "ets")) |>
  group_by(item_id, who) |> summarise(e = sum(abs(forecast - actual)), a = sum(actual)) |> pivot_wider(names_from = who, values_from = e) |> ungroup()
set.seed(SAMPLE_SEED); b <- replicate(5000, {i <- sample(nrow(paired), replace = TRUE); c(sum((paired$ma - paired$win)[i]), sum((paired$ets - paired$win)[i])) / sum(paired$a[i])})
cat("Gain over moving average, 95% range across items:", round(100 * quantile(b[1, ], c(.025, .975)), 2), "| over ETS:", round(100 * quantile(b[2, ], c(.025, .975)), 2), "\n")

# Ranges: how far past forecasts missed, scaled by the size of the forecast, by volume group and weeks ahead
vol <- read_csv(file.path(OUT_DIR, "segments.csv"), show_col_types = FALSE) |> select(item_id, store_id, volume_group)
errs <- final |> left_join(vol, by = c("item_id", "store_id")) |> mutate(ahead = if_else(t - start < 4, "1-4", "5-12"), miss = (actual - forecast) / sqrt(forecast + 1))
cuts <- \(d) d |> group_by(volume_group, ahead) |> summarise(lo = quantile(miss, .1), hi = quantile(miss, .9)) |> ungroup()
cover <- map(tune_starts, \(s) errs |> filter(start == s) |> left_join(cuts(filter(errs, start != s)), by = c("volume_group", "ahead")) |>
               mutate(lower = pmax(0, forecast + lo * sqrt(forecast + 1)), upper = forecast + hi * sqrt(forecast + 1))) |> list_rbind()
cat("\n80% RANGE coverage on starts left out:", pct(mean(cover$actual >= cover$lower & cover$actual <= cover$upper)), "% | below:", pct(mean(cover$actual < cover$lower)), " above:", pct(mean(cover$actual > cover$upper)), "\n")
write_csv(cuts(errs), file.path(OUT_DIR, "range_widths.csv"))

# Reconciliation with the final item forecasts
series <- build_series(x); cl <- parallel::makePSOCKcluster(4); parallel::clusterExport(cl, c("x", "gh", "series", "final"))
invisible(parallel::clusterEvalQ(cl, {source("R/12_reconcile_functions.R"); data.table::setDTthreads(1)}))
lv <- parallel::parLapplyLB(cl, tune_starts, \(s) suppressWarnings(forecast_levels(s, x, gh, series, final[final$start == s, ])), chunk.size = 1); parallel::stopCluster(cl)
wape_of <- function(fs, l) { i <- series$level == l; sum(abs(unlist(map2(fs, lv, \(f, a) (f - a$actual)[i, ])))) / sum(unlist(map(lv, \(a) a$actual[i, ]))) }
methods <- names(lv[[1]]$methods)
lev_scores <- expand_grid(level = LEVELS, method = methods) |> mutate(wape = map2_dbl(level, method, \(l, m) wape_of(map(lv, \(f) f$methods[[m]]), l)))
pick <- lev_scores |> filter(level != "item-store") |> group_by(level) |> slice_min(wape, n = 1, with_ties = FALSE) |> ungroup() |> bind_rows(tibble(level = "item-store", method = "sum_of_items"))
make_base <- function(f) { b <- f$methods$sum_of_items; for (i in seq_len(nrow(pick))) { r <- series$level == pick$level[i]; b[r, ] <- f$methods[[pick$method[i]]][r, ] }; b }
errors_of <- function(fs) do.call(cbind, map(fs, \(f) { e <- make_base(f) - f$actual; e[f$S %*% f$live == 0, ] <- NA; e }))
rec <- map(set_names(RECONCILE), \(m) map(seq_along(lv), \(i) reconcile_start(lv[[i]], make_base(lv[[i]]), errors_of(lv[-i]), rowMeans(make_base(lv[[i]])), m)))
rs <- imap(rec, \(r, m) tibble(method = m, level = LEVELS, wape = map_dbl(LEVELS, \(l) wape_of(r, l)))) |> list_rbind()
avg <- rs |> group_by(method) |> summarise(mean_wape = mean(wape)) |> arrange(match(method, RECONCILE)); best <- avg$method[avg$mean_wape <= min(avg$mean_wape) + TIE_POINTS][1]
cat("\nPICKED PER LEVEL\n"); print(as.data.frame(pick[c("level", "method", "wape")] |> mutate(wape = pct(wape))))
cat("\nRECONCILIATION\n"); print(rs |> mutate(wape = pct(wape)) |> pivot_wider(names_from = level, values_from = wape) |> left_join(avg |> mutate(mean_wape = round(100 * mean_wape, 2)), by = "method") |> as.data.frame()); cat("Chosen:", best, "\n")
cat("\nBASELINES by level\n"); print(lev_scores |> filter(method %in% c("last_year", "moving_avg", "ets")) |> mutate(wape = pct(wape)) |> pivot_wider(names_from = level, values_from = wape) |> as.data.frame())

write_csv(tibble(option = win$option, blend = win$blend, reconcile = best), file.path(OUT_DIR, "frozen_method.csv")); write_csv(pick, file.path(OUT_DIR, "frozen_level_methods.csv"))
cat("\nCHECKS\n"); cat(if (max(unlist(map(rec[[best]], \(p) max(abs(p - series |> summing_matrix(nrow(x$keys)) %*% tail(p, nrow(x$keys))))))) < 1e-6) "PASS" else "FAIL", "levels add up\n")
cat(if (min(final$forecast) >= 0) "PASS" else "FAIL", "no negative forecasts\n"); cat(if (max(final$t) < first_test && all(is.na(x$units[, first_test:n]))) "PASS" else "FAIL", "test-year sales were blanked out\n")
best_week <- final |> left_join(tibble(item_id = x$keys$item_id, store_id = x$keys$store_id, top = apply(x$units, 1, \(u) if (all(is.na(u))) NA else max(u, na.rm = TRUE))), by = c("item_id", "store_id"))
cat("Forecasts above twice the item's best week:", sum(best_week$forecast > 2 * pmax(best_week$top, 5), na.rm = TRUE), "of", nrow(final), "\n")
