# 00_download_sparcs.R
# One-at-a-time alternative to scripts/00_download_parallel.sh (use that one:
# Health Data NY limits each connection to ~1.4 MB/s, so parallel is far faster).
# Downloads each year listed in scripts/sparcs_ids.txt into data/raw/.
# Usage (from the project root): Rscript scripts/00_download_sparcs.R

ids <- utils::read.table("scripts/sparcs_ids.txt", comment.char = "#",
                         col.names = c("year", "id"), colClasses = "character")
out_dir <- file.path("data", "raw")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
options(timeout = 60 * 60 * 3)  # allow up to 3 hours per file

for (i in seq_len(nrow(ids))) {
  dest <- file.path(out_dir, sprintf("sparcs_inpatient_%s.csv", ids$year[i]))
  if (file.exists(paste0(dest, ".done"))) { message(ids$year[i], ": already done"); next }
  url <- sprintf("https://health.data.ny.gov/api/views/%s/rows.csv?accessType=DOWNLOAD", ids$id[i])
  message(ids$year[i], ": downloading ...")
  ok <- tryCatch(utils::download.file(url, dest, mode = "wb", quiet = TRUE) == 0,
                 error = function(e) FALSE)
  if (ok) writeLines(format(Sys.time()), paste0(dest, ".done"))
  message(ids$year[i], if (ok) sprintf(": done (%.0f MB)", file.size(dest) / 1e6) else ": FAILED")
}
