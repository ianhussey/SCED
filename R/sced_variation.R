#' Confidence intervals for how much participants vary
#'
#' [sced_multilevel()] estimates how much participants differ in their baseline level and in their change, how much
#' scores vary within a participant, and their autocorrelation. With few participants these estimates are very imprecise, and an
#' estimate near zero does not show that participants responded alike. This function adds 95% confidence intervals.
#'
#' The intervals are those values that a likelihood ratio test would not reject (profile likelihood), based on the
#' restricted likelihood of the model. Standard deviations cannot be negative, so their intervals can start at zero. The
#' intervals are approximate. This takes a few seconds.
#'
#' @param model A result of [sced_multilevel()].
#' @return A data frame with one row per estimate: `sd_baseline` and `sd_change`, the standard deviations between
#' participants of the baseline level and of the change, `sd_error`, the standard deviation of the errors, and, if the
#' model has it, `autocorrelation`. The columns are `estimate`, `ci_lwr`, and `ci_upr`.
#' @export
#' @examples
#' \donttest{
#' multilevel <- sced_multilevel(simulated_data, time = "calendar")
#' sced_variation(multilevel)
#' }
sced_variation <- function(model) {

  check_multilevel_result(model)
  estimates <- unlist(model$variation)
  estimates <- estimates[!is.na(estimates)]
  n <- length(estimates)
  deviance <- restricted_deviance(model$model_fit)

  # in units of the errors' SD, so that all parameters have similar sizes
  scale <- c(rep(estimates[["sd_error"]], 3), 1)[seq_len(n)]
  lower <- c(0, 0, 1e-3, -0.99)[seq_len(n)]
  upper <- c(Inf, Inf, Inf, 0.99)[seq_len(n)]
  best <- estimates / scale
  smallest <- function(start, free, fixed) {
    stats::optim(start, function(x) {
      parameters <- fixed
      parameters[free] <- x
      deviance(parameters * scale)
    }, method = "L-BFGS-B", lower = lower[free], upper = upper[free])
  }
  overall <- smallest(best, rep(TRUE, n), best)
  best <- overall$par
  critical <- overall$value + stats::qchisq(0.95, 1)

  rows <- lapply(seq_len(n), function(i) {
    excess <- function(value) {
      fixed <- best
      fixed[i] <- value
      smallest(best[-i], seq_len(n) != i, fixed)$value - critical
    }
    c(estimate = unname(estimates[i]), ci_lwr = profile_limit(excess, best[i], lower[i], -1) * scale[i],
      ci_upr = profile_limit(excess, best[i], upper[i], 1) * scale[i])
  })
  data.frame(parameter = names(estimates), do.call(rbind, rows))
}


# Where `excess` crosses zero, going from `estimate` in one direction, or `bound` if it does not
profile_limit <- function(excess, estimate, bound, direction) {
  if (direction * (bound - estimate) <= 1e-6) return(unname(bound))
  step <- 0.25
  inside <- estimate
  repeat {
    outside <- if (direction > 0) min(estimate + step, bound) else max(estimate - step, bound)
    if (excess(outside) > 0) break
    if (outside == bound) return(unname(bound))
    if (step > 1e4) return(Inf)
    inside <- outside
    step <- step * 2
  }
  stats::uniroot(excess, sort(c(inside, outside)), tol = 1e-3)$root
}


# A function that returns -2 times the restricted log likelihood, up to a constant, of the model of sced_multilevel(),
# given the SDs of the baseline level, of the change, and of the errors, and, if modelled, the autocorrelation
restricted_deviance <- function(fit) {
  data <- fit$data
  X <- stats::model.matrix(stats::formula(fit), data)
  blocks <- lapply(split(seq_len(nrow(data)), data$Participant), function(rows) {
    list(x = X[rows, , drop = FALSE], y = data$Score[rows], in_b = as.numeric(data$Condition[rows] == "B"),
         lag = abs(outer(data$Timepoint[rows], data$Timepoint[rows], "-")), identity = diag(length(rows)))
  })
  function(parameters) {
    XVX <- 0
    XVy <- 0
    yVy <- 0
    log_det <- 0
    for (block in blocks) {
      correlation <- if (length(parameters) == 4) parameters[4]^block$lag else block$identity
      V <- parameters[1]^2 + parameters[2]^2 * outer(block$in_b, block$in_b) + parameters[3]^2 * correlation
      root <- chol(V)
      x <- backsolve(root, block$x, transpose = TRUE)
      y <- backsolve(root, block$y, transpose = TRUE)
      XVX <- XVX + crossprod(x)
      XVy <- XVy + crossprod(x, y)
      yVy <- yVy + sum(y^2)
      log_det <- log_det + 2 * sum(log(diag(root)))
    }
    root <- chol(XVX)
    log_det + 2 * sum(log(diag(root))) + yVy - sum(backsolve(root, XVy, transpose = TRUE)^2)
  }
}
