#' Fit one multilevel model to all participants' data
#'
#' Models everyone's scores at once, instead of analysing each participant and then meta-analysing their effect sizes.
#' Each participant has their own baseline level and their own change between phases, and both are assumed to vary
#' around a mean across participants. The change is in the units of `Score`.
#'
#' The model is fitted by restricted maximum likelihood with [nlme::lme()]. The equivalent code is returned as `code`,
#' so that you can extend the model yourself. The standard error, degrees of freedom, *p* value, and interval use the
#' method of Kenward and Roger (1997), which is made for small samples. They differ from those of `summary(model_fit)`,
#' whose degrees of freedom are based mostly on the number of measurements, and whose *p* values are too small when
#' there are few participants.
#'
#' **To make use of the staggered starts of a multiple baseline design, include time in the model.** Without it, anything
#' that changes everyone's scores over time, such as natural recovery, is counted as part of the effect. The article
#' [From SCED to multilevel modeling](https://ianhussey.github.io/sced/articles/multilevel-models.html) introduces these
#' models, and shows how often each gives false positives.
#'
#' As with the rest of the package, a difference between phases in a single baseline A-B design does not show that the
#' intervention caused it. See `vignette("uses-and-misuses")`.
#'
#' @section More than two phases:
#' In designs such as ABAB, the model estimates one change for each participant: the difference between condition A and
#' condition B. It assumes that this is the same each time that the intervention is introduced, and that scores return to
#' the baseline level each time that it is withdrawn. Check this with [sced_plot()] and [sced_changes()]. Withdrawing
#' the intervention makes it easier to tell its effect from that of time, also if all participants change phase at the
#' same timepoints, but the intervention is still introduced later than the baseline, so include time in the model here too.
#'
#' @section The prediction interval:
#' The confidence interval is about the mean change. The prediction interval is about individuals: it is where the true
#' change of a new participant, from the same population as these, would be expected to be. If it includes zero, some
#' people may change in the opposite direction to the mean. It uses the estimated standard deviation of the change between
#' participants, and a *t* distribution with one degree of freedom fewer than the number of participants.
#'
#' With few participants, this standard deviation is estimated poorly, so treat the interval as a rough guide. It is
#' sometimes estimated as almost zero, and the interval is then too narrow.
#'
#' @inheritParams sced_analysis
#' @param time `"none"` models only the change between phases. `"linear"` adds a straight trend over `Timepoint`,
#' shared by all participants. `"calendar"` adds a separate shared level for every timepoint, so that the effect is
#' estimated by comparing participants who have started the intervention with those who have not. `"calendar"` needs a
#' concurrent multiple baseline design, i.e., participants measured at the same timepoints who start the intervention
#' at different ones.
#' If you leave `time` out, `"none"` is used, with a warning. Set `time = "none"` yourself if that is what you want.
#' @param autocorrelation If `TRUE`, errors of adjacent timepoints are correlated (first order autoregressive). Requires
#' whole number timepoints. Gaps between timepoints are taken into account.
#'
#' @return A list with the following elements.
#' \describe{
#'   \item{effect}{Data frame with the mean change from phase A to phase B, in the units of `Score`, its standard error, degrees of freedom, *p* value, 95% confidence interval (`ci_lwr`, `ci_upr`), and 95% prediction interval (`pi_lwr`, `pi_upr`). See the section on the prediction interval.}
#'   \item{participants}{Data frame with each participant's change, both as estimated from their data alone (`difference`, the difference between phase means) and as estimated by the model (`multilevel`), which is pulled towards the mean across participants. If `time` is not `"none"`, only the second is adjusted for time.}
#'   \item{variation}{Data frame with the standard deviation between participants of the baseline level and of the change, the standard deviation of the errors, and the autocorrelation.}
#'   \item{code}{The code of the model, as text.}
#'   \item{model_fit}{The fitted model, which can be passed to nlme's functions.}
#' }
#' @seealso [sced_randomization_test()] for a test that needs no model of time, if starts were randomly assigned, and
#' [sced_analysis()] and [sced_meta_analysis()] for the two step analysis.
#' @references
#' Kenward, M. G., & Roger, J. H. (1997). Small sample inference for fixed effects from restricted maximum likelihood.
#' *Biometrics, 53*(3), 983-997. \doi{10.2307/2533558}
#' @export
#' @examples
#' multilevel <- sced_multilevel(simulated_data, time = "calendar")
#' multilevel$effect
#' multilevel$participants
#' cat(multilevel$code)
sced_multilevel <- function(data, time = c("none", "linear", "calendar"), autocorrelation = TRUE) {

  time_missing <- missing(time)
  time <- match.arg(time)
  data <- as.data.frame(check_sced_data(data))
  data$Participant <- factor(data$Participant)
  k <- nlevels(data$Participant)

  if (k < 3) {
    stop("At least three participants are needed for a multilevel model.", call. = FALSE)
  }
  if (autocorrelation && any(data$Timepoint != round(data$Timepoint))) {
    stop("`Timepoint` must contain whole numbers to estimate autocorrelation.", call. = FALSE)
  }
  if (autocorrelation && any(duplicated(data[c("Participant", "Timepoint")]))) {
    stop("Timepoints must be unique within participants to estimate autocorrelation.", call. = FALSE)
  }
  starts <- tapply(data$Timepoint[data$Condition == "B"], data$Participant[data$Condition == "B"], min)
  if (time == "calendar" && !any(tapply(data$Condition, data$Timepoint, function(x) length(unique(x))) == 2)) {
    stop("`time = \"calendar\"` needs participants to change phase at different timepoints, so that some are in ",
         "phase A while others are in phase B.", call. = FALSE)
  }

  fixed <- switch(time,
                  none = Score ~ Condition,
                  linear = Score ~ Condition + Timepoint,
                  calendar = Score ~ Condition + factor(Timepoint))
  # keep the caller's search path out of the formula's environment
  environment(fixed) <- globalenv()

  fit <- tryCatch(
    do.call(nlme::lme, list(
      fixed = fixed,
      random = list(Participant = nlme::pdDiag(~ Condition)),
      correlation = if (autocorrelation) nlme::corAR1(form = ~ Timepoint | Participant),
      data = data,
      control = nlme::lmeControl(opt = "optim", maxIter = 200, msMaxIter = 500))),
    error = function(e) stop("The multilevel model could not be fitted: ", conditionMessage(e), call. = FALSE))

  estimate <- nlme::fixef(fit)[["ConditionB"]]
  small_sample <- kenward_roger(fit, "ConditionB")
  se <- small_sample$se
  df <- small_sample$df
  effect <- data.frame(k = k, estimate = estimate, se = se, df = df,
                       p = 2 * stats::pt(-abs(estimate / se), df),
                       ci_lwr = estimate - stats::qt(0.975, df) * se,
                       ci_upr = estimate + stats::qt(0.975, df) * se)

  # the true change of a new participant, as in a random effects meta-analysis
  sd_change <- suppressWarnings(as.numeric(nlme::VarCorr(fit)["ConditionB", "StdDev"]))
  pi_margin <- stats::qt(0.975, k - 1) * sqrt(se^2 + sd_change^2)
  effect$pi_lwr <- estimate - pi_margin
  effect$pi_upr <- estimate + pi_margin

  phase_means <- tapply(data$Score, list(data$Participant, data$Condition), mean)
  participants <- data.frame(Participant = levels(data$Participant),
                             difference = unname(phase_means[, "B"] - phase_means[, "A"]),
                             multilevel = estimate + nlme::ranef(fit)[levels(data$Participant), "ConditionB"])

  sds <- suppressWarnings(as.numeric(nlme::VarCorr(fit)[, "StdDev"]))
  variation <- data.frame(sd_baseline = sds[1], sd_change = sds[2], sd_error = sds[3],
                          autocorrelation = if (autocorrelation) {
                            unname(stats::coef(fit$modelStruct$corStruct, unconstrained = FALSE))
                          } else {
                            NA_real_
                          })

  code <- paste0("nlme::lme(", paste(deparse(fixed), collapse = " "), ",\n",
                 "          random = list(Participant = nlme::pdDiag(~ Condition)),\n",
                 if (autocorrelation) "          correlation = nlme::corAR1(form = ~ Timepoint | Participant),\n",
                 "          data = data,\n",
                 "          control = nlme::lmeControl(opt = \"optim\", maxIter = 200, msMaxIter = 500))\n")

  if (time_missing) warn_time_not_set(starts)

  list(effect = effect, participants = participants, variation = variation, code = code, model_fit = fit)
}


# Warn that the user did not choose how to account for time. `starts` are the participants' first timepoints in phase B.
warn_time_not_set <- function(starts) {
  problem <- "`time` was not set, so any change over time, such as natural recovery, is counted as part of the effect. "
  advice <- if (length(unique(starts)) > 1) {
    "Set `time = \"calendar\"` or `time = \"linear\"` to adjust for it. This matters: see ?sced_multilevel. "
  } else {
    paste("All participants started phase B at the same timepoint, so the two cannot be told apart, unless you assume",
          "that the change over time is a straight line (`time = \"linear\"`). ")
  }
  warning(problem, advice, "To leave time out without this warning, set `time = \"none\"`.", call. = FALSE)
}


# Standard error and degrees of freedom of one fixed effect by the method of Kenward and Roger (1997, Biometrics).
# For a single effect, the degrees of freedom are the same as Satterthwaite's.
#
# `fit` must be a model from sced_multilevel(), whose covariance parameters are the variances of the baseline level,
# of the change, and of the errors, and the autocorrelation.
kenward_roger <- function(fit, term) {

  data <- fit$data
  X <- stats::model.matrix(stats::formula(fit), data)
  sigma2 <- fit$sigma^2
  random <- diag(as.matrix(nlme::getVarCov(fit)))
  autocorrelated <- !is.null(fit$modelStruct$corStruct)
  rho <- if (autocorrelated) stats::coef(fit$modelStruct$corStruct, unconstrained = FALSE)[[1]] else 0

  n_x <- ncol(X)
  n_theta <- if (autocorrelated) 4 else 3
  XVX <- matrix(0, n_x, n_x)
  P <- replicate(n_theta, matrix(0, n_x, n_x), simplify = FALSE)
  Q <- S <- replicate(n_theta, P, simplify = FALSE)
  traces <- matrix(0, n_theta, n_theta)

  # the covariance matrix has one block per participant, so sums over participants are enough
  for (rows in split(seq_len(nrow(data)), data$Participant)) {

    x <- X[rows, , drop = FALSE]
    in_b <- as.numeric(data$Condition[rows] == "B")
    ones <- matrix(1, length(rows), length(rows))
    lag <- if (autocorrelated) {
      abs(outer(data$Timepoint[rows], data$Timepoint[rows], "-"))
    } else {
      1 - diag(length(rows))
    }
    correlation <- rho^lag

    # derivatives of the covariance matrix with respect to each parameter
    first <- list(ones, outer(in_b, in_b), correlation)
    if (autocorrelated) {
      slope <- ifelse(lag >= 1, lag * rho^pmax(lag - 1, 0), 0)
      curvature <- ifelse(lag >= 2, lag * (lag - 1) * rho^pmax(lag - 2, 0), 0)
      first[[4]] <- sigma2 * slope
    }

    V <- random[1] * first[[1]] + random[2] * first[[2]] + sigma2 * correlation
    V_inverse <- chol2inv(chol(V))
    Vx <- V_inverse %*% x
    products <- lapply(first, function(d) V_inverse %*% d)

    XVX <- XVX + crossprod(x, Vx)
    for (i in seq_len(n_theta)) {
      P[[i]] <- P[[i]] - crossprod(Vx, first[[i]] %*% Vx)
      for (j in seq_len(n_theta)) {
        Q[[i]][[j]] <- Q[[i]][[j]] + crossprod(Vx, first[[i]] %*% products[[j]] %*% Vx)
        traces[i, j] <- traces[i, j] + sum(products[[i]] * t(products[[j]]))
      }
    }
    if (autocorrelated) {
      mixed <- crossprod(Vx, slope %*% Vx)
      S[[3]][[4]] <- S[[3]][[4]] + mixed
      S[[4]][[3]] <- S[[4]][[3]] + mixed
      S[[4]][[4]] <- S[[4]][[4]] + crossprod(Vx, sigma2 * curvature %*% Vx)
    }
  }

  phi <- solve(XVX)
  trace <- function(m) sum(diag(m))

  # expected information of the covariance parameters under restricted maximum likelihood
  information <- traces
  for (i in seq_len(n_theta)) {
    for (j in seq_len(n_theta)) {
      information[i, j] <- (traces[i, j] - 2 * trace(phi %*% Q[[i]][[j]]) +
                              trace(phi %*% P[[i]] %*% phi %*% P[[j]])) / 2
    }
  }
  W <- solve(information, tol = 0)

  adjustment <- matrix(0, n_x, n_x)
  for (i in seq_len(n_theta)) {
    for (j in seq_len(n_theta)) {
      adjustment <- adjustment + W[i, j] * (Q[[i]][[j]] - P[[i]] %*% phi %*% P[[j]] - S[[i]][[j]] / 4)
    }
  }
  adjusted <- phi + 2 * phi %*% adjustment %*% phi

  position <- match(term, colnames(X))
  gradient <- vapply(P, function(p) (phi %*% p %*% phi)[position, position], numeric(1))
  list(se = sqrt(adjusted[position, position]),
       df = 2 * phi[position, position]^2 / as.numeric(t(gradient) %*% W %*% gradient))
}
