# SQL that builds the analysis cohorts and collapses them into binomial cells:
# one row per condition x hospital x year x covariate pattern, with the number
# of discharges (n) and in-hospital deaths (deaths). Every risk adjuster is
# categorical, so a logistic model fit to the cells has exactly the same
# likelihood as one fit to the individual discharges, with far fewer rows.

# Conditions, defined by APR-DRG code.
sparcs_conditions <- c(sepsis = "720", heart_failure = "194", pneumonia = "139")

cohort_sql <- function(in_dir, conditions = sparcs_conditions) {
  sprintf("
  SELECT
    CASE apr_drg_code %s END AS condition,
    CAST(CAST(facility_id AS INTEGER) AS VARCHAR) AS facility_id,  -- 2017+ IDs are zero-padded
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
}

cells_sql <- function(in_dir, out_path, conditions = sparcs_conditions) {
  sprintf("COPY (
    SELECT condition, facility_id, year, age_group, gender, race, ethnicity,
           type_of_admission, soi, rom,
           count(*) AS n, sum(died) AS deaths
    FROM (%s) GROUP BY ALL ORDER BY ALL
  ) TO '%s' (FORMAT parquet, COMPRESSION zstd);", cohort_sql(in_dir, conditions), out_path)
}

cells_summary_sql <- function(cells_path) {
  sprintf("SELECT condition, year, sum(n) AS patients, count(*) AS cells,
         count(DISTINCT facility_id) AS hospitals,
         round(100.0 * sum(deaths) / sum(n), 1) AS mortality_pct
  FROM read_parquet('%s') GROUP BY 1, 2 ORDER BY 1, 2;", cells_path)
}
