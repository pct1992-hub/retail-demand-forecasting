# Forecast every level directly, then reconcile so items add up to stores and the total.

source("R/09_model_functions.R")
MA_WINDOW <- read_csv(file.path(OUT_DIR, "moving_average_windows.csv"), show_col_types = FALSE) |> slice_min(wape, n = 1) |> pull(window)
# In the small set there is one store per state, so state would just repeat store.
LEVELS <- c("total", if (SCALE == "full") "state", "store", "department", "store-department", "item", "item-store")

build_series <- function(x) {
  k <- x$keys |> mutate(dept_id = substr(item_id, 1, 7), all = "all")
  one <- function(level, label) tibble(level = level, name = label) |> mutate(b = row_number()) |>
    group_by(level, name) |> summarise(members = list(b), .groups = "drop")
  d <- bind_rows(one("total", k$all), if (SCALE == "full") one("state", substr(k$store_id, 1, 2)), one("store", k$store_id), one("department", k$dept_id),
                 one("store-department", paste(k$store_id, k$dept_id)), one("item", k$item_id)) |>
    bind_rows(tibble(level = "item-store", name = paste(k$item_id, k$store_id), members = as.list(seq_len(nrow(k)))))
  mutate(d, id = row_number())
}
summing_matrix <- function(series, n_bottom) t(vapply(series$members, \(m) as.numeric(seq_len(n_bottom) %in% m), numeric(n_bottom)))

# Models for the upper levels: the same regression form as the item model, with and without
# a yearly cycle, which is visible in totals even though it's lost in single-item noise.
UPPER_SPECS <- list(
  own_d0    = log(y + 1) ~ snap + xmas + halloween + price_index + pdq(0:2, 0, 0:2) + PDQ(0, 0, 0),
  own_d1    = log(y + 1) ~ 0 + snap + xmas + halloween + price_index + pdq(0:2, 1, 0:2) + PDQ(0, 0, 0),
  season_d0 = log(y + 1) ~ snap + xmas + halloween + price_index + s1 + c1 + pdq(0:2, 0, 0:2) + PDQ(0, 0, 0),
  season_d1 = log(y + 1) ~ 0 + snap + xmas + halloween + price_index + s1 + c1 + pdq(0:2, 1, 0:2) + PDQ(0, 0, 0))

upper_table <- function(s, x, series) {
  T <- s + HORIZON - 1
  low <- model_table(s, x) |> mutate(b = match(paste(item_id, store_id), paste(x$keys$item_id, x$keys$store_id)))
  value <- x$units[, max(1, s - 52):(s - 1)] * x$price[, max(1, s - 52):(s - 1)]
  low$w <- (rowSums(value, na.rm = TRUE) + 1e-6)[low$b]   # each item's dollar sales in the year before the start
  map(which(series$level != "item-store"), function(j) {
    m <- series$members[[j]]; u <- x$units[m, seq_len(s - 1), drop = FALSE]
    y <- ifelse(colSums(!is.na(u)) > 0, colSums(u, na.rm = TRUE), NA)
    if (all(is.na(y))) return(NULL)
    g <- find_gaps(y); first <- which(!is.na(y))[1]
    # Price index: average of each item's price against its usual price, weighted by dollar sales
    low |> filter(b %in% m) |> group_by(t) |>
      summarise(price_index = sum(w * price_rel) / sum(w), snap = mean(snap_days), xmas = max(xmas), halloween = max(halloween), .groups = "drop") |>
      filter(t >= first) |> mutate(id = j, y = c(replace(as.numeric(y), g$gap, NA), rep(NA, HORIZON))[t], open_gap = g$open)
  }) |> list_rbind() |>
    mutate(week_start = x$weeks[t], future = t >= s, a = 2 * pi * as.numeric(week_start) / 365.25, s1 = sin(a), c1 = cos(a)) |>
    group_by(id) |> mutate(normal_weeks = sum(!is.na(y))) |> ungroup() |> select(-a)
}

# All direct forecasts from one start: one matrix (series x 12 weeks) per method
# item: the chosen item-store forecasts for this start, with the bias fix and gap rule applied
forecast_levels <- function(s, x, gh, series, item) {
  nb <- nrow(x$keys); S <- summing_matrix(series, nb); T <- s:(s + HORIZON - 1)
  live <- rowSums(!is.na(x$units[, seq_len(s - 1), drop = FALSE])) > 0
  rates <- return_rates(s, x$foods, gh)
  as_bottom <- function(d, v) { m <- matrix(0, nb, HORIZON); m[cbind(match(paste(d$item_id, d$store_id), paste(x$keys$item_id, x$keys$store_id)), d$t - s + 1)] <- v; m }
  bottom <- as_bottom(item, item$forecast)

  past <- x$units[, seq_len(s - 1), drop = FALSE]
  recent_avg <- rowMeans(past[, (s - MA_WINDOW):(s - 1)], na.rm = TRUE); recent_avg[!live] <- 0   # not on sale yet
  ma <- matrix(recent_avg, nb, HORIZON); ly <- past[, T - 52]; ly[is.na(ly)] <- ma[is.na(ly)]

  tab <- upper_table(s, x, series)
  ts <- tab |> filter(normal_weeks >= 52) |> as_tsibble(key = id, index = week_start)
  bridged <- filter(ts, !future) |> group_by_key() |> mutate(y = approx(t[!is.na(y)], y[!is.na(y)], t, rule = 2)$y) |> ungroup()
  fits <- c(map(UPPER_SPECS, \(f) model(filter(ts, !future), m = ARIMA(!!f))),
            list(ets = model(bridged, m = ETS(y ~ error("A") + trend(c("N", "Ad")) + season("N")))))
  gap_by_id <- distinct(tab, id, open_gap)
  direct <- imap(fits, function(m, nm) {
    f <- as_tibble(forecast(m, filter(ts, future) |> select(-y))) |> left_join(gap_by_id, by = "id", suffix = c("", "_")) |> mutate(h = t - s + 1)
    v <- if (nm == "ets") f$.mean else median(f$y)
    v <- pmax(v, 0) * ifelse(f$open_gap > 0, rates[cbind(pmax(gap_bin(f$open_gap), 1), f$h)], 1)
    out <- S %*% bottom; ok <- !is.na(v)          # short or failed series keep the sum of their items
    out[cbind(f$id[ok], f$h[ok])] <- v[ok]; out
  })
  actual <- x$units[, T]; actual[is.na(actual) | !live] <- 0
  list(s = s, live = live, S = S, actual = S %*% actual,
       methods = c(list(sum_of_items = S %*% bottom, last_year = S %*% ly, moving_avg = S %*% ma), direct))
}

# Reconciliation ---------------------------------------------------------------
# Every method finds the adding-up forecasts closest to the direct ones. They differ in how
# much they trust each series: W holds each series' error variance (and covariance).
project <- function(base, S, W) { Wi <- solve(W); S %*% solve(t(S) %*% Wi %*% S, t(S) %*% Wi %*% base) }
error_weights <- function(E, size) {     # E: series x past errors, NA where a series had no forecast
  n <- rowSums(!is.na(E)); v <- rowMeans(E^2, na.rm = TRUE); few <- n < 12
  v[few] <- NA; v[is.na(v)] <- (size * median(v / pmax(size, 0.1), na.rm = TRUE))[is.na(v)]; pmax(v, 0.05)
}
shrunk_cov <- function(E, v) {
  Z <- E / sqrt(v); Z[is.na(Z)] <- 0; n <- ncol(Z); R <- tcrossprod(Z) / n; diag(R) <- 1
  vr <- (tcrossprod(Z^2) / n - (tcrossprod(Z) / n)^2) / (n - 1); off <- row(R) != col(R)
  lambda <- min(1, max(0, sum(vr[off]) / sum(R[off]^2)))
  R <- (1 - lambda) * R; diag(R) <- 1; list(W = R * tcrossprod(sqrt(v)), lambda = lambda)
}
RECONCILE <- c("bottom_up", "ols", "structural", "error_variance", "min_trace_shrink")
reconcile_start <- function(f, base, E, size, method) {
  if (method == "bottom_up") return(f$S %*% f$methods$sum_of_items[(nrow(f$S) - ncol(f$S) + 1):nrow(f$S), ])
  S <- f$S[, f$live]; rows <- rowSums(S) > 0; S <- S[rows, ]; v <- error_weights(E, size)[rows]
  W <- switch(method, ols = diag(nrow(S)), structural = diag(rowSums(S)), error_variance = diag(v),
              min_trace_shrink = shrunk_cov(E[rows, ], v)$W)
  r <- project(base[rows, ], S, W); b <- tail(r, ncol(S))
  full <- matrix(0, ncol(f$S), HORIZON); full[f$live, ] <- pmax(b, 0)   # no negative sales; totals are re-added after
  out <- f$S %*% full; attr(out, "negatives") <- sum(b < 0); out
}
