# 05_stability.R
# Do hospital ratings stay the same from one period to the next?
#  1. Rate every hospital in each 3-year window (fixed effects and shrinkage).
#  2. Compare each window with the next non-overlapping one, and the two eras.
#  3. Test-retest: simulate two periods from one fitted model in which nothing
#     real changes, to see the agreement the method itself can reach.
# Output: results/ratings_windows.csv, results/stability_pairs.csv,
#         results/ratings_eras.csv, results/stability_eras.csv,
#         results/test_retest.csv
source("R/setup.R")
cells <- load_cells()
n_sim <- 20
n_cores <- max(1L, parallel::detectCores())
set.seed(625)

# 1. Ratings in every window
ratings_w <- rbindlist(lapply(conditions, function(cond) {
  rbindlist(lapply(window_starts, function(s) {
    message(cond, " ", window_label(s))
    r <- rate_hospitals(prep_cells(cells, cond, make_window(s)))
    r[, `:=`(condition = cond, window = window_label(s), start = s)]
  }))
}))
fwrite(ratings_w, "results/ratings_windows.csv")

# 2a. Adjacent non-overlapping windows
pairs <- rbindlist(lapply(conditions, function(cond) {
  rbindlist(lapply(seq_len(nrow(window_pairs)), function(i) {
    a <- ratings_w[condition == cond & start == window_pairs$first[i]]
    b <- ratings_w[condition == cond & start == window_pairs$second[i]]
    cmp <- compare_ratings(a[, .(facility, model, est, rating)], b[, .(facility, model, est, rating)])
    cmp[, `:=`(condition = cond, first = window_label(window_pairs$first[i]),
               second = window_label(window_pairs$second[i]))]
  }))
}))
fwrite(pairs, "results/stability_pairs.csv")

# 2b. The two eras (headline comparison)
ratings_e <- rbindlist(lapply(conditions, function(cond) {
  rbindlist(lapply(names(eras), function(e) {
    r <- rate_hospitals(prep_cells(cells, cond, eras[[e]]))
    r[, `:=`(condition = cond, era = e)]
  }))
}))
fwrite(ratings_e, "results/ratings_eras.csv")
stab_e <- rbindlist(lapply(conditions, function(cond) {
  a <- ratings_e[condition == cond & era == names(eras)[1]]
  b <- ratings_e[condition == cond & era == names(eras)[2]]
  compare_ratings(a, b)[, condition := cond]
}))
fwrite(stab_e, "results/stability_eras.csv")

# 3. Test-retest within the later era: same hospitals, same patients, true
# hospital effects held fixed at the shrinkage estimates; only the binomial
# noise in who dies differs between the two simulated periods.
retest <- rbindlist(lapply(conditions, function(cond) {
  d <- prep_cells(cells, cond, eras[["2021-2023"]])
  fit <- fit_re(d)$fit
  rbindlist(parallel::mclapply(seq_len(n_sim), function(i) {
    set.seed(1000 * match(cond, conditions) + i)
    r1 <- rate_hospitals(simulate_outcomes(d, fit))
    r2 <- rate_hospitals(simulate_outcomes(d, fit))
    compare_ratings(r1, r2)[, `:=`(condition = cond, sim = i)]
  }, mc.cores = n_cores))
}))
fwrite(retest, "results/test_retest.csv")

cat("\nEras 2016-2019 vs 2021-2023:\n"); print(stab_e)
cat("\nAdjacent 3-year windows (mean over pairs):\n")
print(pairs[, .(kappa = mean(kappa), spearman = mean(spearman), pct_same = mean(pct_same)), by = .(condition, model)])
cat("\nTest-retest, nothing real changes (mean over", n_sim, "simulations):\n")
print(retest[, .(kappa = mean(kappa), spearman = mean(spearman), pct_same = mean(pct_same)), by = .(condition, model)])
