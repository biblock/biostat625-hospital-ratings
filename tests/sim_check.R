# Simulation check (run from repo root: Rscript tests/sim_check.R): 80 hospitals with known effects.
suppressPackageStartupMessages(library(data.table))
source("R/models.R"); source("R/bootstrap.R")
set.seed(1)
K <- 80; true <- data.table(facility_id = sprintf("H%02d", 1:K), u = rnorm(K, 0, 0.3))
pts <- data.table(facility_id = sample(true$facility_id, 60000, replace = TRUE,
                                       prob = rgamma(K, 2)),
                  age_group = sample(c("18 to 29","30 to 49","50 to 69","70 or Older"), 60000, TRUE, c(.1,.2,.3,.4)),
                  gender = sample(c("F","M"), 60000, TRUE), race = sample(c("White","Black/African American","Other Race"), 60000, TRUE),
                  ethnicity = sample(c("Not Span/Hispanic","Spanish/Hispanic"), 60000, TRUE),
                  type_of_admission = sample(c("Emergency","Urgent","Elective"), 60000, TRUE, c(.8,.15,.05)),
                  soi = sample(as.character(1:4), 60000, TRUE), rom = sample(c("Minor","Moderate","Major","Extreme"), 60000, TRUE),
                  year = sample(2016:2019, 60000, TRUE), condition = "sepsis")
pts <- merge(pts, true, by = "facility_id")
lp <- -3 + 0.4 * as.integer(factor(pts$age_group)) + 0.6 * match(pts$rom, c("Minor","Moderate","Major","Extreme")) + pts$u
pts[, died := rbinom(.N, 1, plogis(lp))]
cells <- pts[, .(n = .N, deaths = sum(died)), by = .(condition, facility_id, year, age_group, gender, race, ethnicity, type_of_admission, soi, rom)]
cat(sprintf("%d patients -> %d cells (%.0f%% fewer rows), mortality %.1f%%\n",
            nrow(pts), nrow(cells), 100 * (1 - nrow(cells) / nrow(pts)), 100 * mean(pts$died)))
d <- prep_cells(cells, "sepsis", 2016:2019)
# 1. Cell-level and patient-level fits give the same estimates
pd <- prep_cells(pts[, .(condition, facility_id, year, age_group, gender, race, ethnicity, type_of_admission, soi, rom, n = 1L, deaths = died)], "sepsis", 2016:2019)
for (eng in c("glm", "speedglm", "fastglm")) {
  t_cell <- system.time(b_cell <- fit_fe_coef(fe_design(d), d$deaths, d$n, eng))[["elapsed"]]
  t_pt   <- system.time(b_pt   <- fit_fe_coef(fe_design(pd), pd$deaths, pd$n, eng))[["elapsed"]]
  cat(sprintf("%-9s cells %.2fs  patients %.2fs  max |coef diff| %.1e\n", eng, t_cell, t_pt, max(abs(b_cell - b_pt))))
}
# 2. Ratings recover the truth (centered true effects)
r <- rate_hospitals(d)
r <- merge(r, true[, .(facility = facility_id, u = u - mean(u))], by = "facility")
print(r[, .(cor_with_truth = round(cor(est, u), 3), better = sum(rating == "Better"),
            expected = sum(rating == "Expected"), worse = sum(rating == "Worse")), by = model])
# 3. Bootstrap runs and summarises
t <- system.time(bt <- run_bootstrap(d, B = 20))[["elapsed"]]
s <- summarise_bootstrap(bt)
cat(sprintf("20 bootstrap replicates in %.0fs\n", t)); print(head(s[order(model, rank_med)], 4))
