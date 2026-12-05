# How reliable are hospital performance ratings?

BIOSTAT 625 (Fall 2026) final project — Billy Block and Philip [last name].

Public report cards label hospitals as better than, as expected, or worse than
expected on risk-adjusted mortality, usually from a single reporting period. We
measure how much of that label is signal and how much is noise, using 15 years
(2009–2023) of New York State's public, patient-level hospital discharge data
(SPARCS, about 35 million discharges). We rerun the whole rating pipeline under
bootstrap resampling and in sliding time windows, and compare fixed-effects
ratings with shrinkage (random-effects) ratings.

## Data

[Hospital Inpatient Discharges (SPARCS De-Identified)](https://health.data.ny.gov),
New York State Department of Health. One CSV per year, about 1 GB each. Dataset
IDs are in `scripts/sparcs_ids.txt`. Raw and processed data are **not** in this
repo; the scripts download and build them.

## Pipeline

Run from the repo root, in order:

| Step | Script | Output |
| --- | --- | --- |
| 0 | `sh scripts/00_download_parallel.sh` | `data/raw/sparcs_inpatient_<year>.csv` |
| 1 | `Rscript scripts/01_ingest.R` | `data/processed/discharges/sparcs_<year>.parquet` (one schema across years) |
| 2 | `Rscript scripts/02_build_cells.R` | `data/processed/cells.parquet` (hospital × year × covariate-pattern cells) |

Steps for modeling, bootstrap (SLURM on Great Lakes), stability analyses, and the
report will be added as they are built.

## Requirements

R ≥ 4.3 with `DBI`, `duckdb`, `arrow`, `data.table`, `lme4`, `glmmTMB`,
`ggplot2`, `future.apply`, `rmarkdown`.
