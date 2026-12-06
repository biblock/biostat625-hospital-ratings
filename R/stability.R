# Agreement between two sets of ratings for the same hospitals.

# Cohen's kappa for two vectors of categorical ratings.
cohen_kappa <- function(a, b, levels = c("Better", "Expected", "Worse")) {
  tab <- table(factor(a, levels), factor(b, levels))
  n <- sum(tab)
  po <- sum(diag(tab)) / n
  pe <- sum(rowSums(tab) * colSums(tab)) / n^2
  (po - pe) / (1 - pe)
}

# Compare ratings r1 and r2 (outputs of rate_hospitals) model by model,
# over hospitals rated (not "Not estimable") in both.
compare_ratings <- function(r1, r2) {
  m <- merge(r1, r2, by = c("facility", "model"), suffixes = c("_1", "_2"))
  m <- m[rating_1 != "Not estimable" & rating_2 != "Not estimable"]
  m[, .(hospitals = .N,
        flagged_1 = sum(rating_1 != "Expected"), flagged_2 = sum(rating_2 != "Expected"),
        pct_same = 100 * mean(rating_1 == rating_2),
        kappa = cohen_kappa(rating_1, rating_2),
        spearman = stats::cor(est_1, est_2, method = "spearman"),
        flag_kept = sum(rating_1 != "Expected" & rating_1 == rating_2) / max(1, sum(rating_1 != "Expected"))),
    by = model]
}

# Test-retest: simulate two independent periods of outcomes from one fitted
# shrinkage model (hospital effects held fixed), rate each, and compare. This
# is the agreement the rating method can reach when nothing real changes.
simulate_outcomes <- function(d, re_fit) {
  p <- stats::fitted(re_fit)                        # includes hospital effects
  out <- data.table::copy(d)
  out[, deaths := stats::rbinom(.N, n, p)]
  out
}
