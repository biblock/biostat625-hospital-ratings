# Unit tests: run from the repo root with
#   Rscript -e 'testthat::test_dir("tests/testthat")'
old_wd <- setwd(file.path("..", ".."))       # repo root, where R/setup.R expects to run
source("R/setup.R"); source("R/ingest.R")
setwd(old_wd)

# Small simulated dataset: 30 hospitals with known effects.
sim_patients <- function(seed = 1, K = 30, N = 15000) {
  set.seed(seed)
  u <- stats::setNames(rnorm(K, 0, 0.4), sprintf("H%02d", 1:K))
  p <- data.table(facility_id = sample(names(u), N, TRUE),
                  age_group = sample(c("18 to 29", "30 to 49", "50 to 69", "70 or Older"), N, TRUE),
                  gender = sample(c("F", "M"), N, TRUE), race = "White", ethnicity = "Not Span/Hispanic",
                  type_of_admission = sample(c("Emergency", "Urgent"), N, TRUE),
                  soi = sample(as.character(1:4), N, TRUE),
                  rom = sample(c("Minor", "Moderate", "Major", "Extreme"), N, TRUE),
                  year = sample(2021:2023, N, TRUE), condition = "sepsis")
  p[, died := rbinom(.N, 1, plogis(-2 + 0.5 * match(rom, c("Minor", "Moderate", "Major", "Extreme")) + u[facility_id]))]
  list(patients = p, truth = u)
}
to_cells <- function(p) p[, .(n = .N, deaths = sum(died)),
                           by = .(condition, facility_id, year, age_group, gender, race, ethnicity, type_of_admission, soi, rom)]

test_that("fitting to cells gives the same model as fitting to patients", {
  s <- sim_patients()
  dc <- prep_cells(to_cells(s$patients), "sepsis", 2021:2023, min_level = 0)
  dp <- prep_cells(s$patients[, .(condition, facility_id, year, age_group, gender, race, ethnicity,
                                  type_of_admission, soi, rom, n = 1L, deaths = died)], "sepsis", 2021:2023, min_level = 0)
  ec <- hospital_effects_sparse(irls_sparse(fe_design_sparse(dc), dc$deaths, dc$n), dc$facility)
  ep <- hospital_effects_sparse(irls_sparse(fe_design_sparse(dp), dp$deaths, dp$n), dp$facility)
  expect_lt(max(abs(ec$est - ep$est)), 1e-6)
  expect_lt(max(abs(ec$se - ep$se)), 1e-6)
})

test_that("sparse IRLS matches glm with sum-to-zero coding", {
  d <- prep_cells(to_cells(sim_patients(2)$patients), "sepsis", 2021:2023, min_level = 0)
  X <- fe_design(d)
  e1 <- hospital_effects_fe(X, fit_fe_coef(X, d$deaths, d$n, "glm"), d$n, d$facility)
  e2 <- hospital_effects_sparse(irls_sparse(fe_design_sparse(d), d$deaths, d$n), d$facility)
  expect_equal(e1$est, e2$est, tolerance = 1e-6)
  expect_equal(e1$se, e2$se, tolerance = 1e-6)
  expect_equal(sum(e2$est), 0, tolerance = 1e-8)          # deviations from the average hospital
})

test_that("ratings recover simulated hospital effects", {
  s <- sim_patients(3)
  r <- rate_hospitals(prep_cells(to_cells(s$patients), "sepsis", 2021:2023, min_level = 0))
  truth <- s$truth - mean(s$truth)
  for (m in c("fixed", "shrinkage")) {
    x <- r[model == m]
    expect_gt(cor(x$est, truth[x$facility]), 0.8)
  }
})

test_that("classify uses the 95% interval", {
  expect_equal(classify(c(-0.5, 0, 0.5, 0.1), c(0.1, 0.1, 0.1, 0.1)),
               c("Better", "Expected", "Worse", "Expected"))
  expect_equal(classify(NA_real_, NA_real_), "Not estimable")
})

test_that("Cohen's kappa is 1 for identical ratings and 0 for chance agreement", {
  a <- c("Better", "Expected", "Worse", "Expected")
  expect_equal(cohen_kappa(a, a), 1)
  expect_equal(cohen_kappa(rep(c("Better", "Worse"), each = 2), rep(c("Better", "Worse"), 2)), 0)
})

test_that("a bootstrap replicate keeps every hospital's patient count", {
  d <- prep_cells(to_cells(sim_patients(4)$patients), "sepsis", 2021:2023, min_level = 0)
  b <- boot_replicate(boot_units(d))
  expect_equal(b[, sum(n), by = facility][order(facility)]$V1,
               d[, sum(n), by = facility][order(facility)]$V1)
})

test_that("column names are mapped across years", {
  sel <- build_select(c("Permanent Facility Id", "Discharge Year", "Payment Typology 1"))
  expect_match(sel, '"Permanent Facility Id"\\) AS facility_id')
  expect_match(sel, '"Payment Typology 1"\\) AS payment_1')
  expect_match(sel, "NULL::VARCHAR AS age_group")
})
