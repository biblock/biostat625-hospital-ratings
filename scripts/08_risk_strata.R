# 08_risk_strata.R
# Is a hospital that does well with high-risk patients also good with
# low-risk ones? Rate hospitals separately on patients with APR risk of
# mortality Major/Extreme vs Minor/Moderate (2021-2023) and compare.
# Output: results/risk_strata.csv
source("R/setup.R")
cells <- load_cells()
out <- rbindlist(lapply(conditions, function(cond) {
  hi <- rate_hospitals(prep_cells(cells[rom %in% c("Major", "Extreme")], cond, eras[["2021-2023"]]))
  lo <- rate_hospitals(prep_cells(cells[rom %in% c("Minor", "Moderate")], cond, eras[["2021-2023"]]))
  compare_ratings(hi, lo)[, condition := cond]
}))
fwrite(out, "results/risk_strata.csv")
print(out)
