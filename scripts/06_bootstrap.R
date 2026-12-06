# 06_bootstrap.R
# Bootstrap of the full rating pipeline for one condition and era: resample
# patients within each hospital, refit both models, rerate every hospital.
# Replicates are numbered and seeded individually, so a run can be split into
# chunks (e.g. SLURM array tasks) and the chunks combined afterwards.
# Usage: Rscript scripts/06_bootstrap.R <condition> <era> <B> [start] [cores]
#   e.g. Rscript scripts/06_bootstrap.R sepsis 2021-2023 250 1 2
# Output: results/boot/<condition>_<era>_<start>.csv.gz (one row per hospital x model x replicate)
source("R/setup.R")
a <- commandArgs(trailingOnly = TRUE)
cond <- a[1]; era <- a[2]; B <- as.integer(a[3])
start <- if (length(a) >= 4) as.integer(a[4]) else 1L
cores <- if (length(a) >= 5) as.integer(a[5]) else max(1L, parallel::detectCores())

d <- prep_cells(load_cells(), cond, eras[[era]])
u <- boot_units(d)
one <- function(b) {
  set.seed(625L * 1000L + b)                       # replicate b is reproducible on its own
  r <- rate_hospitals(boot_replicate(data.table::copy(u)))
  r[, rep := b]
}
t <- system.time(out <- parallel::mclapply(start:(start + B - 1L), one, mc.cores = cores))[["elapsed"]]
failed <- vapply(out, inherits, logical(1), "try-error")
if (any(failed)) stop(sum(failed), " replicates failed")
out <- rbindlist(out)
dir.create("results/boot", showWarnings = FALSE, recursive = TRUE)
fwrite(out, sprintf("results/boot/%s_%s_%04d.csv.gz", cond, era, start))
message(sprintf("%s %s: replicates %d-%d on %d cores in %.0f s (%.2f s per replicate)",
                cond, era, start, start + B - 1L, cores, t, t / B))
# Log the timing (used for the parallel-scaling results).
fwrite(data.table(condition = cond, era = era, start = start, B = B, cores = cores,
                  seconds = round(t, 1), host = Sys.info()[["nodename"]], date = format(Sys.time())),
       "results/boot_timing.csv", append = file.exists("results/boot_timing.csv"))
