# Choose the method per level and the reconciliation on the year before the test,
# then score once on the three open test starts. The fourth start stays locked.

source("R/12_reconcile_functions.R")
options(width = 170, dplyr.summarise.inform = FALSE)
x <- load_inputs(); gh <- gap_history(x$foods); n <- length(x$weeks); series <- build_series(x)
starts <- n - HORIZON * (N_STARTS:1) + 1; locked <- max(starts); open_starts <- setdiff(starts, locked); tune_starts <- starts - 52
pick_model <- read_csv(file.path(OUT_DIR, "chosen_model.csv"), show_col_types = FALSE)
item_runs <- bind_rows(readRDS(file.path(OUT_DIR, "runs_tuning.rds")), readRDS(file.path(OUT_DIR, "runs_test.rds"))) |> filter(model == pick_model$model) |>
  mutate(forecast = pmax(median + pick_model$blend * (mean - median), 0) * if (pick_model$gap_rule) rate else 1)
cl <- parallel::makePSOCKcluster(N_WORKERS); parallel::clusterExport(cl, c("x", "gh", "series", "item_runs"))
invisible(parallel::clusterEvalQ(cl, {source("R/12_reconcile_functions.R"); data.table::setDTthreads(1)}))
all <- parallel::parLapplyLB(cl, c(tune_starts, open_starts), \(s) suppressWarnings(forecast_levels(s, x, gh, series, item_runs[item_runs$start == s, ])), chunk.size = 1)
parallel::stopCluster(cl)
tune <- all[1:4]; test <- all[5:7]
stopifnot(max(map_dbl(test, "s")) + HORIZON - 1 < locked)

wape <- function(fs, as, lv) { i <- series$level == lv; sum(abs(map2(fs, as, \(f, a) (f - a)[i, ]) |> unlist())) / sum(unlist(map(as, \(a) a[i, ]))) }
table_for <- function(set, get) map(LEVELS, \(lv) tibble(level = lv, wape = wape(map(set, get), map(set, "actual"), lv))) |> list_rbind()

# 1. Method per level: lowest tuning-year WAPE. Item-store keeps the step 5 model.
methods <- names(tune[[1]]$methods)
level_scores <- map(methods, \(m) table_for(tune, \(f) f$methods[[m]]) |> mutate(method = m)) |> list_rbind()
pick <- level_scores |> filter(level != "item-store") |> group_by(level) |> slice_min(wape, n = 1, with_ties = FALSE) |> ungroup() |>
  bind_rows(tibble(level = "item-store", method = "sum_of_items"))
write_csv(level_scores, file.path(OUT_DIR, "level_method_choice.csv"))
make_base <- function(f) { b <- f$methods$sum_of_items; for (i in seq_len(nrow(pick))) { r <- series$level == pick$level[i]; b[r, ] <- f$methods[[pick$method[i]]][r, ] }; b }

# 2. Error sizes come from tuning-year forecasts. When scoring a tuning start, its own errors are left out.
errors_of <- function(fs) do.call(cbind, map(fs, \(f) { e <- make_base(f) - f$actual; e[f$S %*% f$live == 0, ] <- NA; e }))
size_of <- function(f) rowMeans(make_base(f))
recon <- function(f, others, method) reconcile_start(f, make_base(f), errors_of(others), size_of(f), method)
tune_rec <- map(set_names(RECONCILE), \(m) map(seq_along(tune), \(i) recon(tune[[i]], tune[-i], m)))
tune_scores <- imap(tune_rec, \(r, m) map(LEVELS, \(lv) tibble(level = lv, wape = wape(r, map(tune, "actual"), lv))) |> list_rbind() |> mutate(method = m)) |> list_rbind()
# Rule set in advance: lowest average WAPE across the levels; within half a point, the simpler method (listed first)
avg <- tune_scores |> group_by(method) |> summarise(mean_wape = mean(wape)) |> arrange(match(method, RECONCILE))
best <- avg$method[avg$mean_wape <= min(avg$mean_wape) + TIE_POINTS][1]

# 3. Score on the open test starts
test_rec <- map(set_names(RECONCILE), \(m) map(test, \(f) recon(f, tune, m)))
bias <- function(fs, as) sum(map2_dbl(fs, as, \(f, a) sum(f[1, ] - a[1, ]))) / sum(map_dbl(as, \(a) sum(a[1, ])))
test_scores <- c(test_rec, list(base_unreconciled = map(test, make_base)), map(set_names(c("last_year", "moving_avg")), \(m) map(test, \(f) f$methods[[m]]))) |>
  imap(\(r, m) map(LEVELS, \(lv) tibble(level = lv, wape = wape(r, map(test, "actual"), lv))) |> list_rbind() |> mutate(method = m, total_bias = bias(r, map(test, "actual")))) |> list_rbind()
write_csv(bind_rows(mutate(tune_scores, period = "year before"), mutate(test_scores, period = "test year")), file.path(OUT_DIR, "reconciliation_scores.csv"))

pct <- \(v) round(100 * v, 1); wide <- \(d, from) d |> mutate(wape = pct(wape)) |> pivot_wider(names_from = all_of(from), values_from = wape) |> as.data.frame()
cat("\nTUNING YEAR, direct methods by level\n"); print(wide(level_scores, "method")); cat("\nPicked per level\n"); print(as.data.frame(pick[c("level", "method")]))
cat("\nTUNING YEAR, reconciliation\n"); print(wide(tune_scores, "level")); print(as.data.frame(avg |> mutate(mean_wape = pct(mean_wape)))); cat("Chosen:", best, "\n")
cat("\nTEST YEAR\n"); print(wide(test_scores |> mutate(total_bias = pct(total_bias)), "level"))
cat("\nTEST YEAR, total WAPE by start\n"); print(as.data.frame(map(c(test_rec, list(last_year = map(test, \(f) f$methods$last_year))), \(r) map2_dbl(r, test, \(p, f) pct(sum(abs(p[1, ] - f$actual[1, ])) / sum(f$actual[1, ]))))))

# 4. Checks --------------------------------------------------------------------
ok <- function(name, pass) { cat(if (isTRUE(pass)) "PASS" else "FAIL", name, "\n"); isTRUE(pass) }
nb <- nrow(x$keys); adds <- \(p, f) max(abs(p - f$S %*% tail(p, nb)))
saved <- read_csv(file.path(OUT_DIR, "model_accuracy.csv"), show_col_types = FALSE) |> filter(period == "test year", model == "driver_model", cut == "level")
raw_gap <- max(map_dbl(test, \(f) { b <- make_base(f); max(abs(b - f$S %*% tail(b, nb))) }))
res <- c(
  ok("Reconciled forecasts add up at every level", max(unlist(map(test_rec, \(r) map2_dbl(r, test, adds)))) < 1e-6),
  ok(paste0("Before reconciling they did not (largest gap ", round(raw_gap), " units)"), raw_gap > 1),
  ok("No negative forecasts", min(unlist(test_rec)) >= 0),
  ok("Bottom-up matches step 5 (item-store and total)", all.equal(c(filter(test_scores, method == "bottom_up", level == "item-store")$wape, filter(test_scores, method == "bottom_up", level == "total")$wape),
     c(filter(saved, value == "1 item-store")$wape, filter(saved, grepl("total", value))$wape), tolerance = 1e-6)),
  ok("Actual total matches the weekly table", sum(map_dbl(test, \(f) sum(f$actual[1, ]))) == sum(map_dbl(test, \(f) sum(x$units[f$live, f$s:(f$s + HORIZON - 1)], na.rm = TRUE)))))
cat("Negative item forecasts set to zero, by method:", paste(names(test_rec), map_dbl(test_rec, \(r) sum(map_dbl(r, \(p) attr(p, "negatives") %||% 0))), sep = " = ", collapse = ", "), "of", nb * HORIZON * 3, "\n")
# Leakage: scramble everything from the first test start on. The item forecasts have their own check in
# step 11, so this covers the direct forecasts for the upper levels.
s <- open_starts[1]; y <- x; late <- s:n; y$units[, late] <- 9999; y$foods[, late] <- 9999; y$store_total <- map(y$store_total, \(v) replace(v, late, 1e6))
f2 <- suppressWarnings(forecast_levels(s, y, gap_history(y$foods), series, item_runs[item_runs$start == s, ]))
res <- c(res, ok("Forecasts unchanged when later sales are scrambled", isTRUE(all.equal(test[[1]]$methods, f2$methods))))
saveRDS(list(best = best, pick = pick, test = test_rec, series = series, starts = open_starts), file.path(OUT_DIR, "reconciled.rds"))
if (!all(res)) stop("A reconciliation check failed")
