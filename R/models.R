# Risk-adjusted hospital ratings from binomial cells.
# A rating compares each hospital's log-odds of in-hospital death with the
# average hospital after adjusting for patient mix:
#   Better   = 95% interval entirely below 0
#   Worse    = 95% interval entirely above 0
#   Expected = otherwise

risk_terms <- c("age_group", "gender", "race", "ethnicity",
                "type_of_admission", "soi", "rom", "year_f")

# Cells for one condition and set of years, keeping hospitals with at least
# min_n patients. Risk adjusters become factors.
prep_cells <- function(cells, cond, years, min_n = 30) {
  d <- data.table::as.data.table(cells)
  d <- d[condition == cond & year %in% years]
  keep <- d[, .(N = sum(n)), by = facility_id][N >= min_n, facility_id]
  d <- d[facility_id %in% keep]
  d[, year_f := factor(year)]
  for (v in setdiff(risk_terms, "year_f")) data.table::set(d, j = v, value = factor(d[[v]]))
  d[, facility := factor(facility_id)]
  d[]
}

# Model matrix with sum-to-zero hospital coding: hospital k's coefficient is
# its deviation from the average hospital; the last one is minus the sum.
fe_design <- function(d) {
  terms <- risk_terms[vapply(risk_terms, function(v) nlevels(droplevels(d[[v]])) > 1, logical(1))]
  f <- stats::reformulate(c(terms, "facility"))
  stats::model.matrix(f, data = d, contrasts.arg = list(facility = "contr.sum"))
}

# Fit the fixed-effects logistic model with one of three engines. All three
# maximize the same binomial likelihood; they differ only in speed.
fit_fe_coef <- function(X, deaths, n, engine = c("glm", "speedglm", "fastglm")) {
  engine <- match.arg(engine)
  y <- deaths / n
  switch(engine,
    glm = stats::glm.fit(X, y, weights = n, family = stats::binomial())$coefficients,
    speedglm = speedglm::speedglm.wfit(y = y, X = X, weights = n,
                                       family = stats::binomial())$coefficients,
    fastglm = fastglm::fastglm(X, y, weights = n, family = stats::binomial(),
                               method = 2)$coefficients)
}

# Hospital effects (deviation from the average hospital) with standard errors,
# including the hospital whose coefficient is implied by sum-to-zero coding.
# The covariance comes from the observed information X'WX at the estimate.
hospital_effects_fe <- function(X, beta, n, facility) {
  p <- stats::plogis(drop(X %*% beta))
  V <- solve(crossprod(X, X * (n * p * (1 - p))))
  idx <- grep("^facility", colnames(X))
  K <- length(idx) + 1
  A <- rbind(diag(K - 1), rep(-1, K - 1))          # maps K-1 coefs to all K effects
  est <- drop(A %*% beta[idx])
  se  <- sqrt(rowSums((A %*% V[idx, idx]) * A))
  data.table::data.table(facility = levels(facility), est = est, se = se)
}

# Random-intercept (shrinkage) model. Hospital effects are the conditional
# modes (empirical Bayes estimates) with their conditional SDs.
fit_re <- function(d) {
  terms <- risk_terms[vapply(risk_terms, function(v) nlevels(droplevels(d[[v]])) > 1, logical(1))]
  f <- stats::reformulate(c(terms, "(1 | facility)"), response = "cbind(deaths, n - deaths)")
  fit <- lme4::glmer(f, data = d, family = stats::binomial(), nAGQ = 0,
                     control = lme4::glmerControl(calc.derivs = FALSE))
  re <- as.data.frame(lme4::ranef(fit, condVar = TRUE))
  list(fit = fit,
       effects = data.table::data.table(facility = as.character(re$grp),
                                        est = re$condval, se = re$condsd))
}

classify <- function(est, se, level = 0.95) {
  z <- stats::qnorm(1 - (1 - level) / 2)
  out <- ifelse(est + z * se < 0, "Better", ifelse(est - z * se > 0, "Worse", "Expected"))
  out[!is.finite(est) | !is.finite(se) | se > 10] <- "Not estimable"
  out
}

# One complete rating run: fixed effects and shrinkage, classified.
rate_hospitals <- function(d, engine = "speedglm", models = c("fe", "re")) {
  out <- list()
  if ("fe" %in% models) {
    X <- fe_design(d)
    beta <- fit_fe_coef(X, d$deaths, d$n, engine)
    e <- hospital_effects_fe(X, beta, d$n, d$facility)
    e[, `:=`(model = "fixed", rating = classify(est, se))]
    out$fe <- e
  }
  if ("re" %in% models) {
    e <- fit_re(d)$effects
    e[, `:=`(model = "shrinkage", rating = classify(est, se))]
    out$re <- e
  }
  data.table::rbindlist(out, use.names = TRUE)
}
