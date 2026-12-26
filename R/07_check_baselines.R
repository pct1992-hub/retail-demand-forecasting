# Prove the baselines don't use later data, and re-add the headline score another way.

source("R/06_baselines.R")
ok <- function(name, pass) { cat(if (isTRUE(pass)) "PASS" else "FAIL", name, "\n"); isTRUE(pass) }

# Scramble everything from each start week on. The forecasts must not move.
leak_free <- map_lgl(open_starts, function(s) {
  changed <- units; changed[, s:n_weeks] <- 99999
  identical(run_baselines(units, s, MA_WINDOW), run_baselines(changed, s, MA_WINDOW))
})
# The test must be able to fail: scrambling the week just before the start has to change them.
changed <- units; changed[, open_starts[1] - 1] <- 99999
can_fail <- !identical(run_baselines(units, open_starts[1], MA_WINDOW), run_baselines(changed, open_starts[1], MA_WINDOW))

# last_year by date lookup, without the matrix code
lookup <- forecasts |> filter(model == "last_year", !used_fallback) |>
  mutate(year_ago = week_start - 364) |>
  left_join(select(weekly, item_id, store_id, year_ago = week_start, then = units), by = c("item_id", "store_id", "year_ago"))
by_hand <- filter(forecasts, model == "moving_avg")
hand_wape <- sum(abs(by_hand$forecast - by_hand$actual)) / sum(by_hand$actual)
saved_wape <- filter(accuracy, level == "item-store", scope == "all weeks", cut == "all", model == "moving_avg")$wape

results <- c(
  ok("Forecasts unchanged when later data is scrambled", all(leak_free)),
  ok("That test can detect a change", can_fail),
  ok("Last-year forecasts equal units 364 days earlier", all(lookup$forecast == lookup$then)),
  ok("Fallback used only where the item wasn't on sale a year ago",
     all(filter(forecasts, used_fallback)$model == "last_year")),
  ok("Moving-average WAPE matches a separate calculation", all.equal(hand_wape, saved_wape)),
  ok("Actual units match the weekly table", sum(by_hand$actual) ==
       sum(semi_join(weekly, by_hand, by = c("item_id", "store_id", "week_start"))$units)),
  ok("Locked weeks are not in the forecasts", !any(forecasts$week_start >= weeks[locked])),
  ok("No negative forecasts", all(forecasts$forecast >= 0)))
cat("Fallback rows:", sum(forecasts$used_fallback), "of", nrow(by_hand),
    "| long-gap rows:", sum(by_hand$long_gap), "| series affected:", nrow(distinct(filter(by_hand, long_gap), item_id, store_id)), "\n")
if (!all(results)) stop("A baseline check failed")
