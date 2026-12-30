# Internal helpers for autocorrelation. All assume a first order autoregressive
# process that runs through all phases, and evenly spaced measurements.

# Correlation matrix of n consecutive measurements
ar1_matrix <- function(n, autocorrelation) {
  autocorrelation^abs(outer(seq_len(n), seq_len(n), "-"))
}


# Sums of squares and of lagged products of the deviations from each phase's mean
# `phase` must differ between phases of the same condition, e.g., A1 and A2.
lagged_products <- function(score, phase) {
  deviations <- score - stats::ave(score, phase)
  n <- length(score)
  same_phase <- phase[-1] == phase[-n]
  c(lagged = sum((deviations[-1] * deviations[-n])[same_phase]),
    squares = sum(deviations^2))
}


# Expected lag-1 autocorrelation of the deviations, as a function of the true one.
# Deviations from an estimated mean are biased towards negative autocorrelation,
# and this is what makes it possible to correct for that.
#
# The sample autocorrelation is a ratio of quadratic forms in normal variables,
# whose expectation is a one dimensional integral (Sawa, 1978, Journal of Econometrics).
expected_autocorrelation <- function(phase) {
  n <- length(phase)
  same_phase <- outer(phase, phase, "==")
  centring <- diag(n) - same_phase / rowSums(same_phase)
  adjacent <- abs(row(centring) - col(centring)) == 1 & same_phase
  lagged <- centring %*% (0.5 * adjacent) %*% centring

  if (n > 200) {
    # in long series, the ratio of the expectations is close enough and much faster
    return(function(autocorrelation) {
      covariance <- ar1_matrix(n, autocorrelation)
      sum(lagged * covariance) / sum(centring * covariance)
    })
  }

  # trapezoid rule on the log scale
  step <- 0.5
  t <- exp(seq(-25, 25, by = step))

  function(autocorrelation) {
    root <- chol(ar1_matrix(n, autocorrelation))
    squares <- eigen(root %*% centring %*% t(root), symmetric = TRUE)
    keep <- seq_len(n - length(unique(phase)))
    values <- squares$values[keep]
    vectors <- squares$vectors[, keep, drop = FALSE]
    numerator <- colSums(vectors * (root %*% lagged %*% t(root) %*% vectors))

    terms <- 1 + 2 * outer(t, values)
    sum(step * t * exp(-0.5 * rowSums(log(terms))) * as.numeric((1 / terms) %*% numerator))
  }
}


# The same function, interpolated from a grid. Many participants and jackknife
# samples share a design, so each design's curve is kept for the session.
expected_autocorrelation_curve <- function(phase, limit) {
  key <- paste(c(limit, phase), collapse = "")
  if (is.null(expected_curves[[key]])) {
    grid <- seq(-limit, limit, length.out = 39)
    expected <- vapply(grid, expected_autocorrelation(phase), numeric(1))
    expected_curves[[key]] <- stats::splinefun(grid, expected, method = "natural")
  }
  expected_curves[[key]]
}

expected_curves <- new.env(parent = emptyenv())


# Autocorrelation at which the expected lag-1 autocorrelation of the deviations
# equals the observed one. With several participants, they are weighted by their
# residual degrees of freedom. `cases` is a list of data frames with the columns Score and Phase.
estimate_autocorrelation <- function(cases, limit = 0.95) {

  observed <- vapply(cases, function(x) lagged_products(x$Score, x$Phase), numeric(2))
  usable <- observed["squares", ] > 1e-12 &
    vapply(cases, function(x) max(table(x$Phase)) >= 3, logical(1))
  if (!any(usable)) {
    return(NA_real_)
  }
  cases <- cases[usable]
  weights <- vapply(cases, function(x) nrow(x) - length(unique(x$Phase)), numeric(1))
  r <- observed["lagged", usable] / observed["squares", usable]

  # participants with the same design have the same expected values
  designs <- vapply(cases, function(x) paste(x$Phase, collapse = ""), character(1))
  first <- match(unique(designs), designs)
  expected <- lapply(cases[first], function(x) expected_autocorrelation_curve(x$Phase, limit))
  design_weights <- as.numeric(tapply(weights, factor(designs, unique(designs)), sum))

  difference <- function(autocorrelation) {
    sum(design_weights * vapply(expected, function(f) f(autocorrelation), numeric(1))) - sum(weights * r)
  }

  if (difference(-limit) >= 0) {
    return(-limit)
  }
  if (difference(limit) <= 0) {
    return(limit)
  }
  stats::uniroot(difference, c(-limit, limit), tol = 1e-6)$root
}


# Generalized least squares comparison of the phases for one participant, given
# a known autocorrelation. With normal scores the t test and interval are exact.
gls_effect <- function(score, condition, autocorrelation) {

  result <- data.frame(p = NA_real_, hedges_g = NA_real_,
                       hedges_g_ci_lwr = NA_real_, hedges_g_ci_upr = NA_real_)
  n <- length(score)
  df <- n - 2
  if (df < 2 || lagged_products(score, condition)[["squares"]] < 1e-12) {
    return(result)
  }

  # transform to independent errors
  whiten <- t(chol(ar1_matrix(n, autocorrelation)))
  x <- forwardsolve(whiten, cbind(1, condition == "B"))
  y <- forwardsolve(whiten, score)
  inverse <- solve(crossprod(x))
  coefficients <- inverse %*% crossprod(x, y)
  sd_within <- sqrt(sum((y - x %*% coefficients)^2) / df)
  scale <- sqrt(inverse[2, 2])
  t_value <- coefficients[2] / (sd_within * scale)

  result$p <- 2 * stats::pt(-abs(t_value), df)
  result$hedges_g <- hedges_correction(df) * coefficients[2] / sd_within
  limits <- noncentral_t_limits(t_value, df) * scale
  result$hedges_g_ci_lwr <- limits[1]
  result$hedges_g_ci_upr <- limits[2]
  result
}


# 95% confidence interval for the noncentrality parameter of a t statistic
noncentral_t_limits <- function(t_value, df) {
  # pt() is only accurate for noncentrality parameters up to about 37
  limit <- 37
  if (abs(t_value) < limit) {
    find <- function(probability) {
      f <- function(ncp) suppressWarnings(stats::pt(t_value, df, ncp)) - probability
      if (f(-limit) <= 0 || f(limit) >= 0) {
        return(NA_real_)
      }
      stats::uniroot(f, c(-limit, limit), tol = 1e-7)$root
    }
    limits <- c(find(0.975), find(0.025))
    if (!anyNA(limits)) {
      return(limits)
    }
  }

  # beyond that, average the normal probability over the distribution of the sample standard deviation
  ratio <- sqrt(stats::qchisq((seq_len(5000) - 0.5) / 5000, df) / df)
  range <- t_value * ratio
  find <- function(probability) {
    f <- function(ncp) mean(stats::pnorm(range - ncp)) - probability
    stats::uniroot(f, c(min(range) - 10, max(range) + 10), tol = 1e-7)$root
  }
  c(find(0.975), find(0.025))
}
