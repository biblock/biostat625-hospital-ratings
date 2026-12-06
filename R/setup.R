# Shared setup for the analysis scripts: packages, project code, data, and
# the study design (conditions, windows, comparisons) in one place.
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})
for (f in c("R/models.R", "R/fast_fit.R", "R/bootstrap.R", "R/stability.R")) source(f)

load_cells <- function(path = "data/processed/cells.parquet") {
  data.table::as.data.table(arrow::read_parquet(path))
}

conditions <- c("sepsis", "heart_failure", "pneumonia")
condition_labels <- c(sepsis = "Sepsis", heart_failure = "Heart failure", pneumonia = "Pneumonia")

# Rating windows are 3 years, like most public report cards. 2020 (COVID) is
# excluded everywhere. Each "pair" compares a window with the next
# non-overlapping one; the last pair skips over 2020.
window_starts <- c(2009:2017, 2021)
make_window <- function(s) setdiff(s:(s + 2), 2020)
window_label <- function(s) sprintf("%d-%d", s, s + 2)
window_pairs <- data.table(first = c(2009:2014, 2017), second = c(2012:2017, 2021))

# Headline comparison: two eras on ICD-10 coding (which began Oct 2015),
# before and after the 2020 COVID year.
eras <- list(`2016-2019` = 2016:2019, `2021-2023` = 2021:2023)
