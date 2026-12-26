# The frozen method, start to finish. See report/method.md.
#
# By default this is a rehearsal on the year before the test. The February 2016 start is
# scored only when M5_UNLOCK is set to "score-feb-2016". It can be used cleanly once.

source("R/09_model_functions.R")
options(width = 170, dplyr.summarise.inform = FALSE)
UNLOCKED <- Sys.getenv("M5_UNLOCK") == "score-feb-2016"
x <- load_inputs(); n <- length(x$weeks)
test_starts <- n - HORIZON * (N_STARTS:1) + 1; locked <- max(test_starts)
starts <- if (UNLOCKED) test_starts else test_starts - 52
if (!UNLOCKED) { late <- (n - HOLDOUT_WEEKS + 1):n; x$units[, late] <- NA; x$foods[, late] <- NA; x$store_total <- map(x$store_total, \(v) replace(v, late, NA)) }
gh <- gap_history(x$foods)
frozen <- read_csv(file.path(OUT_DIR, "frozen_method.csv"), show_col_types = FALSE)
stopifnot(frozen$option == "average_of_three", frozen$blend == 0, frozen$reconcile == "bottom_up")
MA_WINDOW <- read_csv(file.path(OUT_DIR, "moving_average_windows.csv"), show_col_types = FALSE) |> slice_min(wape, n = 1) |> pull(window)

runs <- run_all(expand_grid(name = c("driver_signed", "ets"), s = starts), x, gh)
key <- c("item_id", "store_id", "start", "t")
baselines <- map(starts, function(s) {   # only weeks before s
  past <- x$units[, seq_len(s - 1)]; ma <- rowMeans(past[, (s - MA_WINDOW):(s - 1)], na.rm = TRUE)
  ly <- past[, s:(s + HORIZON - 1) - 52]; m <- matrix(ma, nrow(past), HORIZON); ly[is.na(ly)] <- m[is.na(ly)]
  tibble(item_id = rep(x$keys$item_id, HORIZON), store_id = rep(x$keys$store_id, HORIZON), start = s, t = rep(s:(s + HORIZON - 1), each = nrow(past)),
         moving_avg = as.vector(m), last_year = as.vector(ly), actual = as.vector(x$units[, s:(s + HORIZON - 1)]))
}) |> list_rbind() |> filter(!is.nan(moving_avg))   # not on sale before the start: no forecast
widths <- read_csv(file.path(OUT_DIR, "range_widths.csv"), show_col_types = FALSE)
info <- read_csv(file.path(OUT_DIR, "segments.csv"), show_col_types = FALSE) |> select(item_id, store_id, dept_id, state_id, volume_group)
part <- \(m, f) runs |> filter(model == m) |> transmute(across(all_of(key)), "{m}" := f)
d <- baselines |>
  inner_join(runs |> filter(model == "driver_signed") |> transmute(across(all_of(key)), driver = pmax(median, 0) * rate), by = key) |>
  inner_join(runs |> filter(model == "ets") |> transmute(across(all_of(key)), ets = pmax(mean, 0) * rate), by = key) |>
  mutate(final = (driver + ets + moving_avg) / 3, ahead = if_else(t - start < 4, "1-4", "5-12")) |>
  left_join(info, by = c("item_id", "store_id")) |> left_join(widths, by = c("volume_group", "ahead")) |>
  mutate(lower = pmax(0, final + lo * sqrt(final + 1)), upper = final + hi * sqrt(final + 1))
stopifnot(nrow(d) == nrow(baselines), !anyNA(d$final), !anyNA(d$actual), !anyNA(d$lower))
saveRDS(d, file.path(OUT_DIR, if (UNLOCKED) "final_test.rds" else "final_rehearsal.rds"))

d <- d |> mutate(set = case_when(!UNLOCKED ~ "rehearsal, year before", start == locked ~ "CLEAN TEST, Feb 2016", TRUE ~ "earlier test starts, already seen"))
long <- d |> pivot_longer(c(final, moving_avg, ets, driver, last_year), names_to = "model", values_to = "forecast")
at <- function(level, ...) long |> group_by(set, model, ..., start, t) |> summarise(f = sum(forecast), a = sum(actual)) |> group_by(set, model) |> summarise(wape = sum(abs(f - a)) / sum(a)) |> mutate(level = level)
levels <- bind_rows(at("1 total"), at("2 state", state_id), at("3 store", store_id), at("4 department", dept_id), at("5 item", item_id), at("6 item-store", item_id, store_id)) |> ungroup()
pct <- \(v) round(100 * v, 1)
cat("\nWAPE\n"); print(levels |> mutate(wape = pct(wape)) |> pivot_wider(names_from = level, values_from = wape) |> as.data.frame())
cat("\nBIAS AND RANGE\n"); print(d |> group_by(set) |> summarise(bias = pct(sum(final - actual) / sum(actual)), range_held = pct(mean(actual >= lower & actual <= upper))) |> as.data.frame())
write_csv(levels, file.path(OUT_DIR, if (UNLOCKED) "final_test_scores.csv" else "final_rehearsal_scores.csv"))
for (s in unique(d$set)) {
  p <- d |> filter(set == s) |> group_by(item_id) |> summarise(a = sum(actual), g = sum(abs(moving_avg - actual) - abs(final - actual)))
  set.seed(SAMPLE_SEED); b <- replicate(5000, {i <- sample(nrow(p), replace = TRUE); sum(p$g[i]) / sum(p$a[i])})
  cat(s, "| gain over moving average:", pct(sum(p$g) / sum(p$a)), "points, 95% range", pct(quantile(b, .025)), "to", pct(quantile(b, .975)), "\n")
}
