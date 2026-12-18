# How reliable are hospital performance ratings?

BIOSTAT 625 final project
Billy Block and Philip Stafie.

Public report cards label hospitals as better than, as expected, or worse than
expected on risk-adjusted mortality, usually from a single 3-year period. We
measure how much of that label is signal and how much is noise, using all 35.4
million New York State inpatient discharges from 2009–2023 (SPARCS). For
sepsis, heart failure and pneumonia we rate hospitals with fixed-effects and
shrinkage (random-intercept) logistic models, then rerun the whole rating
pipeline under 1,000 bootstrap replicates, in sliding time windows, and in
simulations where no hospital truly changes. We also check whether ratings
treat small hospitals differently.

- **Report:** [`report/final_report.pdf`](report/final_report.pdf) (source: `report/report.Rmd`)
- **Decisions and changes, step by step:** [`docs/analysis_log.md`](docs/analysis_log.md)
- **Results (small CSVs, committed):** `results/` · **Figures:** `figures/`

## Data

[Hospital Inpatient Discharges (SPARCS De-Identified)](https://health.data.ny.gov),
New York State Department of Health: one CSV per year, ~1 GB each. Dataset IDs
are in `scripts/sparcs_ids.txt`. Raw and processed data are **not** in this
repo; the scripts download and build them.

## Reproducing the analysis

Run everything from the repo root.

| Step | Command | Output | Time* |
| --- | --- | --- | --- |
| 0. Download | `sh scripts/00_download_parallel.sh` | `data/raw/sparcs_inpatient_<year>.csv` (15 GB) | ~35 min |
| 1. Ingest | `Rscript scripts/01_ingest.R` | `data/processed/discharges/*.parquet` (one schema, 150 MB) | ~20 s |
| 2. Cohorts | `Rscript scripts/02_build_cells.R` | `data/processed/cells.parquet` | ~1 s |
| 3. Descriptives | `Rscript scripts/03_descriptives.R` | `results/descriptives_*.csv` | ~10 s |
| 4. Benchmark | `Rscript scripts/04_benchmark.R cells` (also `patients`, `re`, `parallel`) | `results/benchmark_*.csv` | 1–5 min each |
| 5. Stability | `Rscript scripts/05_stability.R` | `results/ratings_*.csv`, `stability_*.csv`, `test_retest.csv` | ~3 min |
| 6. Bootstrap | `Rscript scripts/06_bootstrap.R sepsis 2021-2023 1000` (repeat for `heart_failure`, `pneumonia`) | `results/boot/*.csv.gz` | ~22 / 10 / 6 min on 2 cores |
| 7. Summarise | `Rscript scripts/07_summarise_bootstrap.R` | `results/bootstrap_*.csv` | ~10 s |
| 8. Risk strata | `Rscript scripts/08_risk_strata.R` | `results/risk_strata.csv` | ~30 s |
| 10. Hospital size | `Rscript scripts/10_volume.R` | `results/volume_groups.csv`, `volume_effect.csv` | ~15 s |
| 9. Figures | `Rscript scripts/09_figures.R` | `figures/*.pdf`, `*.png` | ~10 s |
| Report | `Rscript -e 'rmarkdown::render("report/report.Rmd")'` | `report/report.pdf` | |

\*On a 2-core machine.

Bootstrap replicates are seeded by number, so any split across runs or cores
gives the same result (e.g. `06_bootstrap.R sepsis 2021-2023 500 501` runs
replicates 501-1000).

**Tests:** `Rscript -e 'testthat::test_dir("tests/testthat")'`

**If the R `duckdb` package won't install** (e.g. some ARM Linux machines),
`Rscript scripts/write_pipeline_sql.R <header_dir> <data_dir> > pipeline.sql`
writes the exact SQL that steps 1–2 run, for the DuckDB command-line tool.

## Code layout

| File | What it does |
| --- | --- |
| `R/ingest.R` | Maps each year's column names to one schema; CSV → Parquet SQL |
| `R/cells.R` | Cohort definitions and collapse to binomial cells (SQL) |
| `R/models.R` | Cohort prep, fixed-effects and shrinkage ratings, classification |
| `R/fast_fit.R` | Sparse-matrix IRLS for the fixed-effects model |
| `R/bootstrap.R` | Within-hospital bootstrap of the full rating pipeline |
| `R/stability.R` | Cohen's kappa, rating comparisons, test-retest simulation |
| `R/setup.R` | Shared setup: packages, conditions, windows, eras |

## Requirements

R ≥ 4.3 with `data.table`, `arrow`, `duckdb`, `DBI`, `Matrix`, `lme4`,
`speedglm`, `fastglm`, `ggplot2`, `rmarkdown`, `testthat` (and a LaTeX
installation, e.g. `tinytex`, to knit the PDF).
