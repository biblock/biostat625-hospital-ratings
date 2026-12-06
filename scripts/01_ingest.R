# 01_ingest.R
# Convert every downloaded SPARCS CSV in data/raw/ to Parquet with one common
# schema in data/processed/discharges/. Skips years already converted.
# Usage: Rscript scripts/01_ingest.R [raw_dir] [out_dir]

source("R/ingest.R")
args <- commandArgs(trailingOnly = TRUE)
raw_dir <- if (length(args) >= 1) args[1] else "data/raw"
out_dir <- if (length(args) >= 2) args[2] else "data/processed/discharges"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

files <- list.files(raw_dir, pattern = "\\.csv$", full.names = TRUE)
files <- files[grepl("\\d{4}", basename(files))]

con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
DBI::dbExecute(con, "SET memory_limit = '2GB'")

for (f in files) {
  yr <- regmatches(basename(f), regexpr("\\d{4}", basename(f)))
  out <- file.path(out_dir, sprintf("sparcs_%s.parquet", yr))
  if (file.exists(out)) { message(yr, ": already converted"); next }
  message(yr, ": converting ", basename(f))
  t <- system.time(ingest_year(con, f, out))[["elapsed"]]
  message(sprintf("  done in %.0f s (%.0f MB -> %.0f MB)", t,
                  file.size(f) / 1e6, file.size(out) / 1e6))
}

# Quick check of what was converted, one row per year.
summary_sql <- sprintf(
  "SELECT discharge_year, count(*) AS n_discharges,
          count(DISTINCT facility_id) AS n_facilities,
          sum((facility_id IS NULL)::INT) AS n_missing_facility,
          sum((patient_disposition = 'Expired')::INT) AS n_deaths
   FROM read_parquet('%s/*.parquet') GROUP BY 1 ORDER BY 1", out_dir)
print(DBI::dbGetQuery(con, summary_sql))
DBI::dbDisconnect(con, shutdown = TRUE)
