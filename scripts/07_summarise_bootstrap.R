# 07_summarise_bootstrap.R
# Combine bootstrap chunks and summarise, per hospital and model: probability
# of each rating, 95% interval for its rank, and the original (full-data)
# rating. Output: results/bootstrap_summary.csv, results/bootstrap_overview.csv
source("R/setup.R")
files <- list.files("results/boot", "\\.csv\\.gz$", full.names = TRUE)
boot <- rbindlist(lapply(files, function(f) {
  x <- fread(f, colClasses = list(character = "facility"))
  key <- sub("_[0-9]{4}\\.csv\\.gz$", "", basename(f))
  x[, `:=`(condition = sub("_[0-9]{4}-[0-9]{4}$", "", key), era = sub("^.*_", "", key))]
}))
orig <- fread("results/ratings_eras.csv", colClasses = list(character = "facility"))

summ <- rbindlist(lapply(split(boot, by = c("condition", "era")), function(b) {
  B <- uniqueN(b$rep)
  b <- b[rating != "Not estimable"]
  b[, rank := frank(est), by = .(model, rep)]
  s <- b[, .(B = B, p_better = sum(rating == "Better") / B, p_expected = sum(rating == "Expected") / B,
             p_worse = sum(rating == "Worse") / B,
             rank_lo = quantile(rank, 0.025), rank_hi = quantile(rank, 0.975)),
         by = .(condition, era, model, facility)]
  s
}))
summ <- merge(summ, orig[, .(condition, era, model, facility, est, se, rating)],
              by = c("condition", "era", "model", "facility"), all.x = TRUE)
summ[, p_same := fcase(rating == "Better", p_better, rating == "Worse", p_worse,
                       rating == "Expected", p_expected, default = NA_real_)]
summ[, max_p := pmax(p_better, p_expected, p_worse)]
fwrite(summ, "results/bootstrap_summary.csv")

over <- summ[, .(B = max(B), hospitals = .N,
                 pct_confident = round(100 * mean(max_p >= 0.9), 1),        # same label in >=90% of replicates
                 median_p_same = round(median(p_same, na.rm = TRUE), 2),
                 flagged_p_same = round(median(p_same[rating != "Expected"], na.rm = TRUE), 2),
                 median_rank_width = median(rank_hi - rank_lo)),
             by = .(condition, era, model)]
fwrite(over, "results/bootstrap_overview.csv")
print(over)
