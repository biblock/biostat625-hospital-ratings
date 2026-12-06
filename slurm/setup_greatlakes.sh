#!/bin/bash
# One-time setup on Great Lakes (run on a login node from the repo root):
#   bash slurm/setup_greatlakes.sh
# Installs the R packages into your personal library, downloads the data and
# builds the analysis cells. Takes ~30-60 minutes, mostly the download.
set -e
module load R/4.4.0
Rscript -e 'install.packages(c("data.table","arrow","duckdb","DBI","lme4","Matrix","ggplot2","speedglm","fastglm","testthat"), repos = "https://cloud.r-project.org")'
sh scripts/00_download_parallel.sh
Rscript scripts/01_ingest.R
Rscript scripts/02_build_cells.R
Rscript scripts/05_stability.R          # ratings_eras.csv is needed to summarise the bootstrap
