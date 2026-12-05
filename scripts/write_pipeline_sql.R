# write_pipeline_sql.R
# Writes the exact SQL that scripts 01 and 02 run, as a .sql file for the
# DuckDB command-line tool. Use this on machines where the R duckdb package
# isn't available (e.g. some ARM Linux builds). It needs only each CSV's
# header line, so it can run on a different machine from the data.
# Usage: Rscript scripts/write_pipeline_sql.R <header_dir> <data_root> > pipeline.sql
#   header_dir: folder of sparcs_inpatient_<year>.hdr files (first line of each CSV)
#   data_root:  path to the project's data/ folder on the machine that runs the SQL

source("R/ingest.R"); source("R/cells.R")
args <- commandArgs(trailingOnly = TRUE)
hdr_files <- sort(list.files(args[1], "\\.hdr$", full.names = TRUE))
root <- args[2]
cat("SET memory_limit = '2GB';\n.timer on\n")
for (h in hdr_files) {
  yr <- regmatches(basename(h), regexpr("\\d{4}", basename(h)))
  header <- names(utils::read.csv(h, nrows = 0, check.names = FALSE))
  csv <- file.path(root, "raw", sprintf("sparcs_inpatient_%s.csv", yr))
  out <- file.path(root, "processed/discharges", sprintf("sparcs_%s.parquet", yr))
  cat(sprintf("SELECT 'converting %s' AS step;\n", yr), ingest_sql(csv, out, header), "\n\n")
}
cells <- file.path(root, "processed/cells.parquet")
cat(cells_sql(file.path(root, "processed/discharges"), cells), "\n\n")
cat(cells_summary_sql(cells), "\n")
