# 10_volume.R
# Are ratings systematically different for smaller hospitals? (Question raised
# at the in-class presentation.) For 2021-2023, hospitals are split into
# volume tertiles within each condition, and we check:
#   1. How often each group is flagged Better/Worse (statistical power).
#   2. Whether small hospitals have different risk-adjusted mortality: pooled
#      observed/expected deaths by tertile (expected from the risk model with
#      no hospital term), and the coefficient of log(volume) added to the
#      shrinkage model as a hospital-level covariate.
#   3. How far shrinkage moves each group: mean fixed-effect vs shrinkage
#      estimate by tertile.
#   4. Whether small hospitals' labels are less stable: bootstrap (same label
#      in >= 90% of replicates) and between-era agreement.
# Output: results/volume_groups.csv, results/volume_effect.csv
source("R/setup.R")
cells <- load_cells()
era2 <- eras[["2021-2023"]]
ratings <- fread("results/ratings_eras.csv", colClasses = list(character = "facility"))
boot <- fread("results/bootstrap_summary.csv", colClasses = list(character = "facility"))

groups <- list(); effects <- list()
for (cond in conditions) {
  d <- prep_cells(cells, cond, era2)
  vol <- d[, .(patients = sum(n), deaths = sum(deaths)), by = .(facility = as.character(facility))]
  vol[, tertile := cut(frank(patients, ties.method = "first"), 3, labels = c("Small", "Medium", "Large"))]

  # Expected deaths from patient mix alone (no hospital term)
  terms <- risk_terms[vapply(risk_terms, function(v) nlevels(droplevels(d[[v]])) > 1, logical(1))]
  f0 <- reformulate(terms, response = "cbind(deaths, n - deaths)")
  d[, expected := n * fitted(glm(f0, data = d, family = binomial()))]
  vol <- merge(vol, d[, .(expected = sum(expected)), by = .(facility = as.character(facility))], by = "facility")

  # Volume-outcome: log2(volume), centered, as a hospital-level covariate in
  # the random-intercept model. exp(coef) = odds ratio per doubling of volume.
  d[vol, log2_vol := log2(i.patients), on = .(facility_id = facility)]
  d[, log2_vol := log2_vol - mean(log2(vol$patients))]
  f1 <- reformulate(c(terms, "log2_vol", "(1 | facility)"), response = "cbind(deaths, n - deaths)")
  fit <- lme4::glmer(f1, data = d, family = binomial(), nAGQ = 0,
                     control = lme4::glmerControl(calc.derivs = FALSE))
  b <- lme4::fixef(fit)[["log2_vol"]]; s <- sqrt(diag(as.matrix(vcov(fit))))[["log2_vol"]]
  effects[[cond]] <- data.table(condition = cond, or_per_doubling = exp(b),
                                lo = exp(b - 1.96 * s), hi = exp(b + 1.96 * s),
                                p = 2 * pnorm(-abs(b / s)))

  # Ratings, bootstrap stability and era agreement, joined to volume group
  r2 <- ratings[condition == cond & era == "2021-2023"]
  r1 <- ratings[condition == cond & era == "2016-2019", .(facility, model, rating_1 = rating)]
  r <- merge(r2, vol[, .(facility, tertile)], by = "facility")
  r <- merge(r, r1, by = c("facility", "model"), all.x = TRUE)
  r <- merge(r, boot[condition == cond & era == "2021-2023", .(facility, model, max_p)],
             by = c("facility", "model"), all.x = TRUE)
  g <- r[, .(hospitals = .N,
             pct_better = 100 * mean(rating == "Better"),
             pct_worse = 100 * mean(rating == "Worse"),
             pct_not_estimable = 100 * mean(rating == "Not estimable"),
             mean_est = mean(est, na.rm = TRUE),
             pct_confident = 100 * mean(max_p >= 0.9, na.rm = TRUE),
             pct_same_era = 100 * mean((rating == rating_1)[!is.na(rating_1) & rating_1 != "Not estimable" &
                                                            rating != "Not estimable"])),
         by = .(model, tertile)]
  v <- vol[, .(median_patients = as.numeric(median(patients)), median_deaths = as.numeric(median(deaths)),
               oe = sum(deaths) / sum(expected),
               pct_crude = 100 * sum(deaths) / sum(patients),
               pct_expected = 100 * sum(expected) / sum(patients)), by = tertile]
  groups[[cond]] <- merge(g, v, by = "tertile")[, condition := cond]
}
groups <- rbindlist(groups)[order(condition, model, tertile)]
effects <- rbindlist(effects)
fwrite(groups, "results/volume_groups.csv")
fwrite(effects, "results/volume_effect.csv")
print(groups, digits = 3)
print(effects, digits = 3)
