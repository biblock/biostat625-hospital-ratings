# 04_benchmark.R
# How fast is one rating run, and why? Sepsis 2021-2023 (354,514 patients).
# Compares (a) individual patient rows vs collapsed cells, (b) four ways to fit
# the fixed-effects model, (c) the shrinkage model's fast vs full fit, and
# (d) bootstrap replicates on 1 vs 2 cores.
# Usage: Rscript scripts/04_benchmark.R [part]   part = cells | patients | re | parallel
# Output: results/benchmark_<part>.csv
source("R/setup.R"); source("R/cells.R")
part <- commandArgs(trailingOnly = TRUE)[1]
cells <- load_cells()
d <- prep_cells(cells, "sepsis", 2021:2023)
# Drop the (rare) zero-death hospitals so every engine fits the same model.
tot <- d[, .(D = sum(deaths), N = sum(n)), by = facility]
d <- droplevels(d[facility %in% tot[D > 0 & D < N, facility]])

timed <- function(label, rows, expr) {
  gc()
  t <- system.time(res <- force(expr))[["elapsed"]]
  message(sprintf("%-40s %8d rows  %7.2f s", label, rows, t))
  list(row = data.table(task = label, rows = rows, seconds = t), res = res)
}

fe_engines <- function(dat, unit) {
  out <- list()
  Xd <- fe_design(dat); Xs <- fe_design_sparse(dat)
  for (eng in c("glm", "speedglm", "fastglm")) {
    out[[eng]] <- timed(sprintf("fixed effects, %s, %s", eng, unit), nrow(dat),
                        fit_fe_coef(Xd, dat$deaths, dat$n, eng))
    out[[eng]]$eta <- as.vector(Xd %*% out[[eng]]$res)
  }
  out$sparse <- timed(sprintf("fixed effects, sparse IRLS, %s", unit), nrow(dat),
                      irls_sparse(Xs, dat$deaths, dat$n)$coef)
  out$sparse$eta <- as.vector(Xs %*% out$sparse$res)
  # Same fitted model from every engine? (Compare fitted log-odds, which don't
  # depend on how hospitals are coded.)
  diffs <- sapply(out, function(o) max(abs(o$eta - out$glm$eta)))
  message("max |fitted log-odds - glm|: ", paste(names(diffs), signif(diffs, 2), collapse = ", "))
  rbindlist(lapply(out, `[[`, "row"))
}

if (part == "cells") {
  res <- fe_engines(d, "cells")
} else if (part == "patients") {
  # Rebuild the same cohort one row per patient, straight from the Parquet files.
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  pts <- as.data.table(DBI::dbGetQuery(con, cohort_sql("data/processed/discharges")))
  DBI::dbDisconnect(con, shutdown = TRUE)
  pts <- pts[condition == "sepsis"][, `:=`(n = 1L, deaths = died, died = NULL)]
  p <- prep_cells(pts, "sepsis", 2021:2023, min_level = 200)
  p <- p[, .(n = 1L, deaths = rep(c(1L, 0L), c(deaths, n - deaths))), by = setdiff(names(p), c("n", "deaths"))]
  p <- droplevels(p[facility %in% levels(d$facility)])
  stopifnot(sum(p$n) == sum(d$n), sum(p$deaths) == sum(d$deaths))
  res <- fe_engines(p, "patients")
} else if (part == "re") {
  r1 <- timed("shrinkage, glmer nAGQ=0, cells", nrow(d), fit_re(d))
  f <- stats::reformulate(c(risk_terms, "(1 | facility)"), response = "cbind(deaths, n - deaths)")
  r2 <- timed("shrinkage, glmer nAGQ=1 (Laplace), cells", nrow(d),
              lme4::glmer(f, data = d, family = stats::binomial(), nAGQ = 1))
  message(sprintf("nAGQ=0 vs 1: effect correlation %.4f, max |diff| %.3f, tau %.3f vs %.3f",
                  cor(r1$res$effects$est, lme4::ranef(r2$res)$facility[[1]]),
                  max(abs(r1$res$effects$est - lme4::ranef(r2$res)$facility[[1]])),
                  lme4::getME(r1$res$fit, "theta"), lme4::getME(r2$res, "theta")))
  res <- rbind(r1$row, r2$row)
} else if (part == "parallel") {
  u <- boot_units(prep_cells(cells, "sepsis", 2021:2023))
  one <- function(b) { set.seed(b); r <- rate_hospitals(boot_replicate(copy(u))); r[, rep := b] }
  res <- rbindlist(lapply(1:2, function(cores) {
    timed(sprintf("20 bootstrap replicates, %d core(s)", cores), 20L,
          parallel::mclapply(1:20, one, mc.cores = cores))$row
  }))
}
fwrite(res, sprintf("results/benchmark_%s.csv", part))
