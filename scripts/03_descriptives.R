# 03_descriptives.R
# Patients, hospitals and crude in-hospital mortality by condition and year.
# Output: results/descriptives_by_year.csv, results/descriptives_by_era.csv
source("R/setup.R")
cells <- load_cells()

by_year <- cells[, .(patients = sum(n), deaths = sum(deaths), cells = .N,
                     hospitals = uniqueN(facility_id)), by = .(condition, year)]
by_year[, mortality_pct := round(100 * deaths / patients, 1)]
setorder(by_year, condition, year)
fwrite(by_year, "results/descriptives_by_year.csv")

by_era <- rbindlist(lapply(names(eras), function(e) {
  rbindlist(lapply(conditions, function(cond) {
    d <- prep_cells(cells, cond, eras[[e]])
    hosp <- d[, .(N = sum(n)), by = facility]
    data.table(condition = cond, era = e, patients = sum(d$n),
               mortality_pct = round(100 * sum(d$deaths) / sum(d$n), 1),
               hospitals = nrow(hosp), median_patients_per_hospital = median(hosp$N),
               pct_age70plus = round(100 * d[age_group == "70 or Older", sum(n)] / sum(d$n), 1),
               pct_rom_major_extreme = round(100 * d[rom %in% c("Major", "Extreme"), sum(n)] / sum(d$n), 1),
               cells = nrow(d))
  }))
}))
fwrite(by_era, "results/descriptives_by_era.csv")
print(by_era)
cat(sprintf("Total discharges 2009-2023 in the three cohorts: %s\n", format(sum(by_year$patients), big.mark = ",")))
