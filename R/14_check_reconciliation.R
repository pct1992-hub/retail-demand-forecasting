# Our reconciliation is written out by hand because it uses a gap rule and forecasts chosen
# per level. Confirm the arithmetic matches fabletools' own min_trace() on a plain example.

source("R/12_reconcile_functions.R")
x <- load_inputs(); s <- 226
full <- which(rowSums(is.na(x$units[, (s - 60):(s - 1)])) == 0)
full <- full[x$keys$item_id[full] %in% head(unique(x$keys$item_id[full]), 15)]   # a small example is enough
d <- tibble(b = rep(full, 60), t = rep((s - 60):(s - 1), each = length(full))) |>
  mutate(store_id = x$keys$store_id[b], item_id = x$keys$item_id[b], dept_id = substr(item_id, 1, 7), y = as.numeric(x$units[cbind(b, t)]), week_start = x$weeks[t]) |>
  as_tsibble(key = c(store_id, dept_id, item_id), index = week_start) |> aggregate_key(store_id * (dept_id / item_id), y = sum(y))
f <- d |> model(base = ETS(y ~ error("A") + trend("N") + season("N"))) |>
  reconcile(ols = min_trace(base, method = "ols"), structural = min_trace(base, method = "wls_struct")) |> forecast(h = 2) |> as_tibble()
w <- f |> transmute(st = as.character(store_id), dp = as.character(dept_id), it = as.character(item_id), .model, week_start, .mean) |> pivot_wider(names_from = .model, values_from = .mean) |>
  filter(week_start == min(week_start))
bottom <- filter(w, st != "<aggregated>", it != "<aggregated>")
S <- t(sapply(seq_len(nrow(w)), \(i) as.numeric((w$st[i] == "<aggregated>" | bottom$st == w$st[i]) & (w$dp[i] == "<aggregated>" | bottom$dp == w$dp[i]) & (w$it[i] == "<aggregated>" | bottom$it == w$it[i]))))
mine <- list(ols = project(as.matrix(w$base), S, diag(nrow(S))), structural = project(as.matrix(w$base), S, diag(rowSums(S))))
for (m in names(mine)) { gap <- max(abs(mine[[m]] - w[[m]])); cat(if (gap < 1e-6) "PASS" else "FAIL", m, "matches fabletools on", nrow(w), "series; largest difference", signif(gap, 2), "\n"); if (gap >= 1e-6) stop("mismatch") }
cat("Reconciling changed the base forecasts by up to", round(max(abs(w$ols - w$base)), 1), "units, so the comparison is a real one.\n")
