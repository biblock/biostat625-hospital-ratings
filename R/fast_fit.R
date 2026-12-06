# Fast fixed-effects fitting that uses the structure of the problem.
#
# With treatment coding, each row of the design matrix has one 1 for its
# hospital and a handful of 1s for its covariate levels, so the matrix is
# ~95% zeros. We store it as a sparse Matrix and run iteratively reweighted
# least squares (IRLS) ourselves: each iteration needs only the small p x p
# matrix X'WX, which a sparse cross-product builds quickly.

fe_design_sparse <- function(d) {
  terms <- risk_terms[vapply(risk_terms, function(v) nlevels(droplevels(d[[v]])) > 1, logical(1))]
  Matrix::sparse.model.matrix(stats::reformulate(c(terms, "facility")), data = d)
}

# IRLS for a binomial logit model on cells (deaths out of n).
# Like stats::glm.fit, it starts from the observed (smoothed) rates and halves
# a step whenever the deviance gets worse, which keeps it stable for
# hospitals with extreme mortality. Returns coefficients, the information
# matrix X'WX at the solution, and the number of iterations used.
irls_sparse <- function(X, deaths, n, tol = 1e-8, maxit = 50) {
  binom_dev <- function(eta) {
    mu <- stats::plogis(eta)
    -2 * sum(stats::dbinom(deaths, n, mu, log = TRUE))
  }
  wls_step <- function(eta) {
    mu <- stats::plogis(eta)
    w  <- n * mu * (1 - mu)
    z  <- eta + (deaths - n * mu) / w
    XtWX <- as.matrix(Matrix::crossprod(X, Matrix::Diagonal(x = w) %*% X))
    as.vector(solve(XtWX, as.vector(Matrix::crossprod(X, w * z))))
  }
  eta  <- stats::qlogis((deaths + 0.5) / (n + 1))       # glm's starting values
  beta <- wls_step(eta)
  eta  <- as.vector(X %*% beta)
  dev  <- binom_dev(eta)
  for (it in seq_len(maxit)) {
    new <- wls_step(eta)
    eta_new <- as.vector(X %*% new); dev_new <- binom_dev(eta_new)
    halvings <- 0
    while ((!is.finite(dev_new) || dev_new > dev + 1e-10) && halvings < 30) {
      new <- (new + beta) / 2                              # step-halving
      eta_new <- as.vector(X %*% new); dev_new <- binom_dev(eta_new)
      halvings <- halvings + 1
    }
    converged <- abs(dev_new - dev) < tol * (abs(dev_new) + 0.1)
    beta <- new; eta <- eta_new; dev <- dev_new
    if (converged) break
  }
  mu <- stats::plogis(eta); w <- n * mu * (1 - mu)
  info <- as.matrix(Matrix::crossprod(X, Matrix::Diagonal(x = w) %*% X))
  list(coef = stats::setNames(beta, colnames(X)), info = info, iter = it, deviance = dev)
}

# Hospital effects as deviations from the average hospital, from a
# treatment-coded fit: gamma = (0, b_2, ..., b_K), effect = gamma - mean(gamma).
# This is the same quantity as the sum-to-zero coding in fe_design().
hospital_effects_sparse <- function(fit, facility) {
  idx <- grep("^facility", names(fit$coef))
  K <- length(idx) + 1
  V <- solve(fit$info)[idx, idx]
  A <- diag(K) - 1 / K                      # centering matrix
  A <- A[, -1, drop = FALSE]                # reference hospital's gamma is fixed at 0
  est <- drop(A %*% fit$coef[idx])
  se  <- sqrt(rowSums((A %*% V) * A))
  data.table::data.table(facility = levels(facility), est = est, se = se)
}
