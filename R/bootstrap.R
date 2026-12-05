# Bootstrap of the full rating pipeline. Patients are resampled with
# replacement within each hospital, which keeps every hospital's volume fixed
# (as a real reporting period would). On cells this is a multinomial draw:
# each hospital's patients fall into (cell, died/survived) units, and a
# replicate redraws that hospital's N patients across those units.

# Expand cells into (cell, outcome) units with counts.
boot_units <- function(d) {
  u <- data.table::rbindlist(list(
    d[deaths > 0, c(.SD, list(cnt = deaths, died = 1L)), .SDcols = !c("n", "deaths")],
    d[n - deaths > 0, c(.SD, list(cnt = n - deaths, died = 0L)), .SDcols = !c("n", "deaths")]))
  u[order(facility)]
}

# One replicate: redraw counts within each hospital, then re-collapse to cells.
boot_replicate <- function(u) {
  u[, draw := as.vector(stats::rmultinom(1, sum(cnt), cnt)), by = facility]
  b <- u[draw > 0]
  b[, `:=`(deaths = draw * died, n = draw)]
  keys <- setdiff(names(b), c("cnt", "died", "draw", "deaths", "n"))
  b[, .(n = sum(n), deaths = sum(deaths)), by = keys]
}

# Run B replicates of rate_hospitals(); returns one row per hospital x model x
# replicate. Seeds are set per replicate so any replicate can be reproduced,
# and so replicates can be split across SLURM array tasks.
run_bootstrap <- function(d, B, seed0 = 625L, start = 1L, ...) {
  u <- boot_units(d)
  data.table::rbindlist(lapply(start:(start + B - 1L), function(b) {
    set.seed(seed0 + b)
    r <- rate_hospitals(boot_replicate(data.table::copy(u)), ...)
    r[, rep := b]
  }))
}

# Summaries: each hospital's probability of each rating, and a 95% rank interval.
summarise_bootstrap <- function(boot) {
  probs <- data.table::dcast(boot[, .N, by = .(model, facility, rating)],
                             model + facility ~ rating, value.var = "N", fill = 0)
  rating_cols <- setdiff(names(probs), c("model", "facility"))
  probs[, (rating_cols) := lapply(.SD, function(x) x / max(boot$rep)), .SDcols = rating_cols]
  boot[, rank := rank(est), by = .(model, rep)]
  ranks <- boot[, .(rank_lo = stats::quantile(rank, 0.025), rank_med = stats::median(rank),
                    rank_hi = stats::quantile(rank, 0.975)), by = .(model, facility)]
  merge(probs, ranks, by = c("model", "facility"))
}
