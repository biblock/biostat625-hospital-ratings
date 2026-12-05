# 02_build_cells.R
# Build the analysis cohorts from the Parquet files and collapse them into
# binomial cells: one row per hospital x year x covariate pattern, with the
# number of discharges (n) and in-hospital deaths (deaths). Every risk
# adjuster is categorical, so a logistic model fit to these cells has exactly
# the same likelihood as one fit to the individual discharges, with far fewer rows.
# Usage: Rscript scripts/02_build_cells.R [discharges_dir] [out_dir]

args <- commandArgs(trailingOnly = TRUE)
in_dir  <- if (length(args) >= 1) args[1] else "data/processed/discharges"
out_dir <- if (length(args) >= 2) args[2] else "data/processed"

# Conditions, defined by APR-DRG code.
conditions <- c(sepsis = "720", heart_failure = "194", pneumonia = "139")

con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbExecute(con, "SET memory_limit = '2GB'")

cohort_sql <- sprintf("
  SELECT
    CASE apr_drg_code %s END AS condition,
    facility_id,
    CAST(discharge_year AS INTEGER) AS year,
    age_group, gender, race, ethnicity, type_of_admission,
    apr_severity_of_illness_code AS soi,
    apr_risk_of_mortality AS rom,
    (patient_disposition = 'Expired')::INT AS died
  FROM read_parquet('%s/*.parquet')
  WHERE apr_drg_code IN (%s)
    AND facility_id IS NOT NULL
    AND age_group <> '0 to 17'                      -- adults only
    AND patient_disposition NOT IN (
      'Short-term Hospital',                        -- transfers out: outcome unknown
      'Left Against Medical Advice')                -- standard exclusion
    AND rom IN ('Minor', 'Moderate', 'Major', 'Extreme')",
  paste(sprintf("WHEN '%s' THEN '%s'", conditions, names(conditions)), collapse = " "),
  in_dir, paste0("'", conditions, "'", collapse = ", "))

cells_sql <- sprintf("
  COPY (
    SELECT condition, facility_id, year, age_group, gender, race, ethnicity,
           type_of_admission, soi, rom,
           count(*) AS n, sum(died) AS deaths
    FROM (%s) GROUP BY ALL ORDER BY ALL
  ) TO '%s/cells.parquet' (FORMAT parquet, COMPRESSION zstd)", cohort_sql, out_dir)
DBI::dbExecute(con, cells_sql)

# Summary by condition and year: patients, cells, hospitals, mortality.
print(DBI::dbGetQuery(con, sprintf("
  SELECT condition, year, sum(n) AS patients, count(*) AS cells,
         count(DISTINCT facility_id) AS hospitals,
         round(100.0 * sum(deaths) / sum(n), 1) AS mortality_pct
  FROM read_parquet('%s/cells.parquet') GROUP BY 1, 2 ORDER BY 1, 2", out_dir)))
DBI::dbDisconnect(con, shutdown = TRUE)
