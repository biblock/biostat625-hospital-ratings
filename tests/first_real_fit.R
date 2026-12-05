# Quick check on real data (sepsis 2016-2018); run from repo root after the pipeline.
suppressPackageStartupMessages(library(data.table))
source("R/models.R")
cells <- as.data.table(arrow::read_parquet("data/processed/cells.parquet"))
d <- prep_cells(cells, "sepsis", 2016:2018)
print(d[, .(N = sum(n), D = sum(deaths)), by = facility][D == 0 | D == N])
t <- system.time(r <- rate_hospitals(d, engine = "speedglm"))[["elapsed"]]
cat(sprintf("full rating run (fixed + shrinkage): %.1fs\n", t))
print(dcast(r[, .N, by = .(model, rating)], rating ~ model, value.var = "N"))
print(r[!is.na(se), .(se_median = median(se), se_max = max(se), sd_effects = sd(est)), by = model])
w <- dcast(r, facility ~ model, value.var = "est")
cat(sprintf("correlation fixed vs shrinkage effects: %.3f\n", cor(w$fixed, w$shrinkage, use = "complete.obs")))
