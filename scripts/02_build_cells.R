# 02_build_cells.R
# Build the sepsis, heart failure and pneumonia cohorts from the Parquet files
# and collapse them into binomial cells (see R/cells.R).
# Usage: Rscript scripts/02_build_cells.R [discharges_dir] [out_dir]

source("R/cells.R")
args <- commandArgs(trailingOnly = TRUE)
in_dir  <- if (length(args) >= 1) args[1] else "data/processed/discharges"
out_dir <- if (length(args) >= 2) args[2] else "data/processed"
cells_path <- file.path(out_dir, "cells.parquet")

con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
DBI::dbExecute(con, "SET memory_limit = '2GB'")
DBI::dbExecute(con, cells_sql(in_dir, cells_path))
print(DBI::dbGetQuery(con, cells_summary_sql(cells_path)))
DBI::dbDisconnect(con, shutdown = TRUE)
