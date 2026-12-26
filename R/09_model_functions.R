# Drivers, gap rule and candidate models. Every function takes a start week s and may use
# sales only from weeks before s. Calendar and planned prices after s are allowed.

source("R/00_config.R")
suppressPackageStartupMessages({library(tsibble); library(fable); library(splines)})

SERIOUS_ZERO <- 4.6   # a zero run counts as a real gap if chance would give it under 1% of the time
                      # (Poisson: exp(-average x weeks) < 0.01, so average x weeks > 4.6)
MIN_GAP <- 4          # and it has lasted at least 4 weeks

load_inputs <- function() {
  weekly <- read_csv(file.path(OUT_DIR, "weekly.csv"), show_col_types = FALSE,
                     col_types = cols(events = "c", event_types = "c")) |> arrange(item_id, store_id, week_start)
  weeks <- sort(unique(weekly$week_start)); keys <- distinct(weekly, item_id, store_id)
  as_m <- function(x) matrix(x, nrow = nrow(keys), byrow = TRUE)
  calendar <- weekly |> distinct(store_id, week_start, snap_days, events) |> mutate(t = match(week_start, weeks)) |> arrange(store_id, t)

  # All Foods items: used for store totals and for how items come back after a gap
  cache <- file.path(OUT_DIR, "all_foods_weekly.rds")
  if (!file.exists(cache)) {
    raw <- fread(file.path(RAW_DIR, SALES_FILE))[cat_id == CATEGORY]
    cal <- fread(file.path(RAW_DIR, CALENDAR_FILE)); pr <- fread(file.path(RAW_DIR, PRICES_FILE))
    d <- grep("^d_", names(raw), value = TRUE); wk <- cal$wm_yr_wk[match(d, cal$d)]
    m <- t(rowsum(t(as.matrix(raw[, ..d])), wk)); m <- m[, as.character(unique(weekly$wm_yr_wk))]
    first <- pr[, .(first = min(wm_yr_wk)), by = .(item_id, store_id)][raw[, .(item_id, store_id)], on = .(item_id, store_id)]$first
    m[outer(first, as.integer(colnames(m)), ">")] <- NA
    saveRDS(list(units = unname(m), store_id = raw$store_id), cache)
  }
  foods <- readRDS(cache); stopifnot(ncol(foods$units) == length(weeks))
  store_total <- map(set_names(unique(keys$store_id)), \(s) colSums(foods$units[foods$store_id == s, ], na.rm = TRUE))
  list(weeks = weeks, keys = keys, units = as_m(weekly$units), price = as_m(weekly$sell_price),
       calendar = calendar, store_total = store_total, foods = foods$units)
}

# Gaps ------------------------------------------------------------------------
# Marks past weeks that sit in a gap, and describes a gap still open at the end.
find_gaps <- function(u) {
  z <- !is.na(u) & u == 0; r <- rle(z); len <- rep(r$lengths, r$lengths)
  gap <- z & len >= LONG_GAP_WEEKS
  open <- if (tail(r$values, 1)) tail(r$lengths, 1) else 0L
  before <- u[seq_along(u) <= length(u) - open & !gap & !is.na(u)]
  level <- if (length(before)) mean(tail(before, 26)) else 0
  if (open < MIN_GAP || open * level < SERIOUS_ZERO) open <- 0L
  if (open > 0) gap[(length(u) - open + 1):length(u)] <- TRUE
  list(gap = gap, open = open, level = level)
}
# Every week in history when a Foods item was in an open gap, with its normal level.
# Built once; each start uses only gaps whose next 12 weeks had finished by then.
gap_history <- function(foods) {
  out <- lapply(seq_len(nrow(foods)), function(i) {
    u <- foods[i, ]; z <- !is.na(u) & u == 0
    if (!any(z)) return(NULL)
    r <- rle(z); ends <- cumsum(r$lengths); starts <- ends - r$lengths + 1
    big <- which(r$values & r$lengths >= MIN_GAP & starts > 1)
    long <- z & rep(r$lengths, r$lengths) >= LONG_GAP_WEEKS
    res <- lapply(big, function(k) {
      b <- u[seq_len(starts[k] - 1)][!long[seq_len(starts[k] - 1)]]; b <- b[!is.na(b)]
      if (!length(b)) return(NULL)
      lv <- mean(tail(b, 26)); n <- MIN_GAP:r$lengths[k]; n <- n[n * lv >= SERIOUS_ZERO]
      if (length(n)) cbind(i, t = starts[k] + n - 1, open = n, level = lv)
    })
    do.call(rbind, res)
  })
  do.call(rbind, out)
}
gap_bin <- function(open) findInterval(open, c(4, 8, 13, 26))
# Of the normal level, how much was being sold h weeks after a gap had lasted this long?
return_rates <- function(s, foods, gh) {
  g <- gh[gh[, "t"] <= s - 1 - HORIZON, , drop = FALSE]; bin <- gap_bin(g[, "open"])
  sapply(seq_len(HORIZON), \(h) tapply(foods[cbind(g[, "i"], g[, "t"] + h)], factor(bin, 1:4), sum) /
           tapply(g[, "level"], factor(bin, 1:4), sum))
}

# Calendar drivers ------------------------------------------------------------
# Item sales are too noisy to show a holiday effect, so estimate SNAP, holiday and seasonal
# effects from total Foods sales in each store and pass them down to its items.
HOLIDAYS <- c("SuperBowl", "Easter", "MemorialDay", "IndependenceDay", "LaborDay", "Halloween", "Thanksgiving", "Christmas", "NewYear")
calendar_effects <- function(s, x) {
  map(names(x$store_total), function(st) {
    d <- filter(x$calendar, store_id == st, t < s + HORIZON); ev <- strsplit(coalesce(d$events, ""), "; ")
    H <- sapply(HOLIDAYS, \(h) as.numeric(map_lgl(ev, \(e) h %in% e)))
    S <- cbind(snap = d$snap_days); a <- 2 * pi * as.numeric(d$week_start) / 365.25
    F <- cbind(s1 = sin(a), c1 = cos(a), s2 = sin(2 * a), c2 = cos(2 * a))
    past <- d$t < s; X <- cbind(S, H, F); trend <- ns(d$t[past], df = max(2, round(sum(past) / 52)))
    b <- coef(lm(log(x$store_total[[st]][d$t[past]]) ~ X[past, ] + trend))[1 + seq_len(ncol(X))]; b[is.na(b)] <- 0
    tibble(store_id = st, t = d$t, snap_days = d$snap_days, xmas = H[, "Christmas"], halloween = H[, "Halloween"],
           cal = as.vector(cbind(S, H) %*% b[1:(1 + length(HOLIDAYS))]), season = as.vector(F %*% tail(b, 4)))
  }) |> list_rbind()
}

# One table per start: history plus the 12 future weeks -------------------------
model_table <- function(s, x) {
  cal <- calendar_effects(s, x); T <- s + HORIZON - 1
  map(seq_len(nrow(x$keys)), function(i) {
    u <- x$units[i, seq_len(s - 1)]; g <- find_gaps(u); p <- x$price[i, seq_len(T)]; first <- which(!is.na(u))[1]
    if (is.na(first)) return(NULL)
    usual <- vapply(seq_len(T), \(t) median(p[max(first, min(t, s - 1) - 25):min(t, s - 1)], na.rm = TRUE), 0)
    tibble(item_id = x$keys$item_id[i], store_id = x$keys$store_id[i], t = first:T,
           y = c(replace(as.numeric(u), g$gap, NA), rep(NA, HORIZON))[first:T], future = t >= s,
           price_rel = log(p / usual)[first:T], open_gap = g$open)
  }) |> list_rbind() |> left_join(cal, by = c("store_id", "t")) |>
    group_by(item_id, store_id) |> mutate(normal_weeks = sum(!is.na(y))) |> ungroup() |>
    mutate(week_start = x$weeks[t])
}

# Candidates -------------------------------------------------------------------
# Two versions of each ARIMA. d0 returns toward the series' own average; d1 carries on from
# the latest level. The tuning year picks between them, rather than a statistical test per
# series, because what matters here is which one forecasts better.
d0 <- quote(pdq(0:2, 0, 0:2) + PDQ(0, 0, 0)); d1 <- quote(0 + pdq(0:2, 1, 0:2) + PDQ(0, 0, 0))
DRIVER_SETS <- list(plain = NULL, own = quote(snap_days + xmas + halloween + price_rel),
                    pooled = quote(cal + season + price_rel), no_price = quote(cal + season))
ARIMA_SPECS <- list()
for (nm in names(DRIVER_SETS)) for (d in c("d0", "d1")) {
  rhs <- if (is.null(DRIVER_SETS[[nm]])) get(d) else call("+", DRIVER_SETS[[nm]], get(d))
  ARIMA_SPECS[[paste("arima", nm, d, sep = "_")]] <- as.formula(call("~", quote(log(y + 1)), rhs))
}

# The options compared in 10_choose_model.R
# The full run drops the no-return-to-average (d1) versions, which were worse in the small tuning year.
CANDIDATES <- if (SCALE == "full") c("arima_plain_d0", "arima_own_d0", "arima_pooled_d0", "arima_no_price_d0", "ets", "ma_drivers_8") else
  c(names(ARIMA_SPECS), "ets", "ma_drivers_4", "ma_drivers_8", "ma_drivers_13")
# Versions of the chosen model with one driver removed. Used only to explain it, not to pick it.
ARIMA_SPECS$drop_price    <- log(y + 1) ~ snap_days + xmas + halloween + pdq(0:2, 0, 0:2) + PDQ(0, 0, 0)
ARIMA_SPECS$drop_snap     <- log(y + 1) ~ xmas + halloween + price_rel + pdq(0:2, 0, 0:2) + PDQ(0, 0, 0)
ARIMA_SPECS$drop_holidays <- log(y + 1) ~ snap_days + price_rel + pdq(0:2, 0, 0:2) + PDQ(0, 0, 0)
# Final-round versions, without the Christmas and Halloween terms.
# driver_signed also refits without price wherever the price effect comes out positive: a higher
# price selling more is almost always an accident of the history, such as a price cut during a gap.
ARIMA_SPECS$driver_signed <- ARIMA_SPECS$drop_holidays
ARIMA_SPECS$snap_only     <- log(y + 1) ~ snap_days + pdq(0:2, 0, 0:2) + PDQ(0, 0, 0)

# Two guards on the drivers. Without them, an item whose price had only ever moved 0.1% got a
# meaningless price effect, and a planned 10.6% increase turned that into millions of units.
#   1. A driver is used only if the item has lived through it often enough to learn from.
#   2. Planned prices are held to the range the item has already seen, so nothing is extrapolated.
MIN_PRICE_WEEKS <- 8   # normal weeks with a price at least 1% away from usual
guard_drivers <- function(tab) {
  tab |> group_by(item_id, store_id) |> mutate(
    seen = !future & !is.na(y),
    price_rel = pmin(pmax(price_rel, min(price_rel[seen], Inf)), max(price_rel[seen], -Inf)),
    use_price = sum(seen & abs(price_rel) >= 0.01) >= MIN_PRICE_WEEKS,
    use_xmas = any(xmas[seen] == 1), use_halloween = any(halloween[seen] == 1)) |> ungroup() |> select(-seen)
}
fit_fable <- function(tab, name) {
  tab <- guard_drivers(filter(tab, normal_weeks >= 26))
  spec <- if (name == "ets") character() else all.vars(ARIMA_SPECS[[name]])
  tab <- mutate(tab, dropped = paste(if_else("price_rel" %in% spec & !use_price, "price_rel", ""),
                                     if_else("xmas" %in% spec & !use_xmas, "xmas", ""), if_else("halloween" %in% spec & !use_halloween, "halloween", "")))
  # Items that lack the same drivers are fitted together, with those terms taken out of the formula
  map(split(tab, tab$dropped), \(g) fit_group(g, name, setdiff(strsplit(g$dropped[1], " +")[[1]], ""))) |> list_rbind()
}
without_terms <- function(spec, drop) {
  keep <- function(e) if (is.call(e) && identical(e[[1]], as.name("+")) && length(e) == 3) {
    a <- keep(e[[2]]); b <- keep(e[[3]]); if (is.null(a)) b else if (is.null(b)) a else call("+", a, b)
  } else if (is.name(e) && as.character(e) %in% drop) NULL else e
  spec[[3]] <- keep(spec[[3]]); spec
}
fit_group <- function(tab, name, drop) {
  ts <- tab |> as_tsibble(key = c(item_id, store_id), index = week_start)
  past <- filter(ts, !future); ahead <- filter(ts, future) |> select(-y)
  if (name == "ets") {   # ETS can't skip missing weeks, so gaps are bridged with a straight line
    past <- past |> group_by_key() |> mutate(y = approx(t[!is.na(y)], y[!is.na(y)], t, rule = 2)$y) |> ungroup()
    m <- model(past, m = ETS(y ~ error("A") + trend(c("N", "Ad")) + season("N")))
  } else m <- model(past, m = ARIMA(!!without_terms(ARIMA_SPECS[[name]], drop)))
  redo <- NULL
  if (name == "driver_signed" && !"price_rel" %in% drop) {
    wrong <- tidy(m) |> filter(term == "price_rel", estimate > 0) |> distinct(item_id, store_id)
    if (nrow(wrong)) {
      redo <- fit_group(semi_join(tab, wrong, by = c("item_id", "store_id")), name, c(drop, "price_rel"))
      m <- anti_join(m, wrong, by = c("item_id", "store_id")); ahead <- anti_join(ahead, wrong, by = c("item_id", "store_id"))
      if (!nrow(m)) return(redo)
    }
  }
  f <- forecast(m, ahead)
  as_tibble(f) |> transmute(item_id, store_id, t, mean = .mean, median = median(y),
                            lower = quantile(y, 0.1), upper = quantile(y, 0.9)) |> bind_rows(redo)
}
ma_drivers <- function(tab, window) {
  tab |> mutate(index = exp(cal + season)) |> group_by(item_id, store_id) |>
    mutate(base = mean(tail((y / index)[!is.na(y)], window)),
           base = if_else(is.nan(base), 0, base)) |> ungroup() |>   # priced but never sold: forecast zero
    filter(future) |>
    transmute(item_id, store_id, t, mean = base * index, median = mean)
}
# Runs one candidate from one start. Series with under 26 normal weeks, and any series whose
# model fails to fit, use the driver-adjusted average instead. Failures are counted.
run_candidate <- function(s, name, x, gh, tab = model_table(s, x)) {
  rates <- return_rates(s, x$foods, gh)
  simple <- ma_drivers(tab, 8)
  f <- if (startsWith(name, "ma_drivers")) ma_drivers(tab, as.integer(sub("ma_drivers_", "", name))) else
    bind_rows(fit_fable(tab, name), anti_join(simple, filter(tab, normal_weeks >= 26), by = c("item_id", "store_id")))
  f |> left_join(rename(simple, m2 = mean, d2 = median), by = c("item_id", "store_id", "t")) |>
    mutate(failed = is.na(mean), mean = coalesce(mean, m2), median = coalesce(median, d2)) |> select(-m2, -d2) |>
    left_join(distinct(tab, item_id, store_id, open_gap), by = c("item_id", "store_id")) |>
    mutate(model = name, start = s, weeks_ahead = t - s + 1L, week_start = x$weeks[t],
           rate = if_else(open_gap > 0, rates[cbind(pmax(gap_bin(open_gap), 1), weeks_ahead)], 1))
}
run_all <- function(jobs, x, gh) {
  cl <- parallel::makePSOCKcluster(min(N_WORKERS, nrow(jobs))); on.exit(parallel::stopCluster(cl))
  tabs <- tempfile("tab"); dir.create(tabs); on.exit(unlink(tabs, recursive = TRUE), add = TRUE)
  parallel::clusterExport(cl, c("x", "gh", "tabs"), envir = environment())
  parallel::clusterEvalQ(cl, {source("R/09_model_functions.R"); data.table::setDTthreads(1)})
  parallel::parLapplyLB(cl, unique(jobs$s), \(s) saveRDS(model_table(s, x), file.path(tabs, s)), chunk.size = 1)  # once per start
  parallel::clusterMap(cl, \(s, name) suppressWarnings(run_candidate(s, name, x, gh, readRDS(file.path(tabs, s)))), jobs$s, jobs$name, .scheduling = "dynamic") |> bind_rows()
}
