# Internal helpers. None of these are exported.

# Check that `data` has the structure that the package requires, and return the
# four relevant columns with incomplete rows removed, Condition as a character
# vector, and rows sorted by timepoint within participant.
check_sced_data <- function(data, call = "sced_analysis") {

  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  required <- c("Participant", "Timepoint", "Score", "Condition")
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns) > 0) {
    stop("`data` is missing the required column(s): ",
         paste(missing_columns, collapse = ", "), ".", call. = FALSE)
  }

  if (!is.numeric(data$Score)) {
    stop("`Score` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(data$Timepoint)) {
    stop("`Timepoint` must be numeric.", call. = FALSE)
  }

  data <- data |>
    dplyr::ungroup() |>
    dplyr::select(dplyr::all_of(required)) |>
    dplyr::mutate(Condition = as.character(Condition))

  n_incomplete <- sum(!stats::complete.cases(data))
  if (n_incomplete > 0) {
    message(n_incomplete, " row(s) with missing values were removed.")
    data <- tidyr::drop_na(data)
  }

  unknown_conditions <- setdiff(unique(data$Condition), c("A", "B"))
  if (length(unknown_conditions) > 0) {
    stop("`Condition` must contain only \"A\" and \"B\". Also found: ",
         paste(unknown_conditions, collapse = ", "), ".", call. = FALSE)
  }

  phases <- data |>
    dplyr::group_by(Participant) |>
    dplyr::summarize(both = all(c("A", "B") %in% Condition),
                     ordered = !both || max(Timepoint[Condition == "A"]) < min(Timepoint[Condition == "B"]),
                     duplicated = any(duplicated(Timepoint)),
                     .groups = "drop")

  if (nrow(phases) == 0) {
    stop("`data` contains no complete rows.", call. = FALSE)
  }
  if (!all(phases$both)) {
    stop("Every participant must have data in both phase A and phase B. Check participant(s): ",
         paste(phases$Participant[!phases$both], collapse = ", "), ".", call. = FALSE)
  }
  if (!all(phases$ordered)) {
    warning("Phase A should end before phase B starts, as this package is for A-B designs. ",
            "Check the timepoints of participant(s): ",
            paste(phases$Participant[!phases$ordered], collapse = ", "), ".", call. = FALSE)
  }
  if (any(phases$duplicated)) {
    warning("Some timepoints are duplicated within participant(s): ",
            paste(phases$Participant[phases$duplicated], collapse = ", "), ".", call. = FALSE)
  }

  dplyr::arrange(data, Participant, Timepoint)
}


# Evaluate `code` with a fixed seed and then put the user's random number
# generator back as it was. If `seed` is NULL the generator is used as is.
with_local_seed <- function(seed, code) {

  if (is.null(seed)) {
    return(force(code))
  }

  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  } else {
    on.exit(suppressWarnings(rm(".Random.seed", envir = globalenv())), add = TRUE)
  }

  set.seed(seed)
  force(code)
}


# Exact small sample bias correction for Cohen's d (Hedges, 1981)
hedges_correction <- function(df) {
  exp(lgamma(df / 2) - log(sqrt(df / 2)) - lgamma((df - 1) / 2))
}


# Large sample variance of Hedges' g, for independent observations.
hedges_g_variance <- function(g, n_a, n_b) {
  df <- n_a + n_b - 2
  hedges_correction(df)^2 * (1 / n_a + 1 / n_b + g^2 / (2 * df))
}


# Approximate sampling variance of Ruscio's A, for independent observations (Newcombe, 2006, method 5)
ruscios_A_variance <- function(A, n_a, n_b) {
  m <- (n_a + n_b) / 2 - 1
  A * (1 - A) * (1 + m * (1 - A) / (2 - A) + m * A / (1 + A)) / (n_a * n_b)
}


# Mean Ruscio's A across participants, with a t interval on the logit scale.
# The standard error comes from the variation between participants, and not from
# the participants' own standard errors, which are 0 when phases do not overlap.
# With equal weights it is sd(A) / sqrt(k). With other weights, it is the CR2
# robust standard error, with Satterthwaite degrees of freedom (Tipton, 2015).
pool_ruscios_A <- function(A, n_a, n_b, weights = "equal") {

  usable <- !is.na(A)
  A <- A[usable]
  k <- length(A)
  result <- data.frame(k = k, pred = mean(A), ci.lb = NA_real_, ci.ub = NA_real_, df = NA_real_, pval = NA_real_)

  if (k < 2 || isTRUE(all.equal(min(A), max(A)))) {
    warning("The confidence interval of the mean Ruscio's A cannot be calculated, as all participants have the ",
            "same value.", call. = FALSE)
    return(result)
  }

  # each participant's assumed variance, which determines the weights
  variance <- rep(1, k)
  if (weights == "random_effects") {
    # evaluated at the mean A, so that weights do not depend on participants' own effects
    sampling_variance <- ruscios_A_variance(mean(A), n_a[usable], n_b[usable])
    tau2 <- metafor::rma(yi = A, vi = sampling_variance, method = "REML",
                         control = list(stepadj = 0.5, maxiter = 1000))$tau2
    variance <- sampling_variance + tau2
  }

  w <- (1 / variance) / sum(1 / variance)
  result$pred <- sum(w * A)
  adjusted <- w^2 / (1 - w)
  se <- sqrt(sum(adjusted * (A - result$pred)^2))
  residual_covariance <- diag(variance) - 1 / sum(1 / variance)
  result$df <- sum(adjusted * diag(residual_covariance))^2 /
    sum(outer(adjusted, adjusted) * residual_covariance^2)

  # delta method
  se_logit <- se / (result$pred * (1 - result$pred))
  limits <- stats::plogis(stats::qlogis(result$pred) + c(-1, 1) * stats::qt(0.975, result$df) * se_logit)
  result$ci.lb <- limits[1]
  result$ci.ub <- limits[2]
  result$pval <- 2 * stats::pt(-abs(stats::qlogis(result$pred) / se_logit), result$df)
  result
}


# Fixed number of decimal places, as a string, rounding half up
format_number <- function(x, digits = 2) {
  formatC(janitor::round_half_up(x, digits), digits = digits, format = "f")
}


# Slope of the ranked scores on the ranked timepoints, within one phase
rank_trend <- function(score, timepoint) {

  n <- length(score)
  result <- data.frame(estimate = NA_real_, ci_lwr = NA_real_, ci_upr = NA_real_)

  if (n < 2) {
    return(result)
  }

  x <- rank(timepoint)
  y <- rank(score)
  sxx <- sum((x - mean(x))^2)
  if (sxx == 0) {
    return(result)
  }

  result$estimate <- sum((x - mean(x)) * (y - mean(y))) / sxx

  if (n > 2) {
    residuals <- y - mean(y) - result$estimate * (x - mean(x))
    se <- sqrt(sum(residuals^2) / (n - 2) / sxx)
    margin <- stats::qt(0.975, n - 2) * se
    result$ci_lwr <- result$estimate - margin
    result$ci_upr <- result$estimate + margin
  }

  result
}


# Monte Carlo permutation test of the difference in means between phases.
# The observed arrangement is counted as one of the permutations, so that p is
# never exactly zero (Phipson & Smyth, 2010).
permutation_p <- function(score, condition, n_permutations) {

  if (length(unique(score)) == 1) {
    return(NA_real_)
  }

  p <- coin::pvalue(
    coin::independence_test(Score ~ Condition,
                            data = data.frame(Score = score, Condition = factor(condition)),
                            distribution = coin::approximate(nresample = n_permutations))
  )

  (as.numeric(p) * n_permutations + 1) / (n_permutations + 1)
}


# Hedges' g with a bootstrapped standard error and BCa interval, for one case
hedges_g_boot <- function(score, condition, n_boots, participant = "") {

  a <- score[condition == "A"]
  b <- score[condition == "B"]
  df <- length(score) - 2
  result <- data.frame(hedges_g = NA_real_, hedges_g_se = NA_real_,
                       hedges_g_ci_lwr = NA_real_, hedges_g_ci_upr = NA_real_)

  # no change at all between any two timepoints
  if (length(unique(score)) == 1) {
    result$hedges_g <- 0
    return(result)
  }

  sum_of_squares <- sum((a - mean(a))^2) + sum((b - mean(b))^2)
  if (df < 2 || isTRUE(all.equal(sum_of_squares, 0))) {
    warning("Hedges' g cannot be calculated for participant ", participant,
            ", as scores do not vary within phases or there are too few of them.", call. = FALSE)
    return(result)
  }

  result$hedges_g <- hedges_correction(df) * (mean(b) - mean(a)) / sqrt(sum_of_squares / df)

  fit <- tryCatch(
    suppressWarnings(
      bootES::bootES(data.frame(Score = score, Condition = condition),
                     R           = n_boots,
                     data.col    = "Score",
                     group.col   = "Condition",
                     contrast    = c(A = -1, B = 1),
                     effect.type = "hedges.g",
                     ci.type     = "bca",
                     ci.conf     = 0.95)
    ),
    error = function(e) NULL
  )

  resamples <- if (is.null(fit)) numeric(0) else fit$t[is.finite(fit$t)]

  if (is.null(fit) || length(resamples) < 0.95 * n_boots || !all(is.finite(fit$bounds))) {
    # too many resamples had no variation, so their g is undefined
    warning("Hedges' g could not be bootstrapped for participant ", participant,
            ", as scores vary too little. Its standard error and interval are returned as NA.",
            call. = FALSE)
    return(result)
  }

  result$hedges_g_se <- stats::sd(resamples)
  result$hedges_g_ci_lwr <- fit$bounds[1]
  result$hedges_g_ci_upr <- fit$bounds[2]
  result
}


# Flag participants whose baseline is unusually variable relative to the others.
# Works on log(MAD), whose sampling variance does not depend on its true value.
# 1.36 / n is the large sample variance of log(MAD) for normal data.
flag_deviation_outliers <- function(deviation, n) {

  flagged <- rep(NA, length(deviation))
  usable <- which(!is.na(deviation) & deviation > 0)

  if (length(usable) < 3) {
    warning("Deviation outliers were not assessed, as fewer than three participants have a ",
            "baseline median absolute deviation above zero.", call. = FALSE)
    return(flagged)
  }

  yi <- log(deviation[usable])
  fit <- metafor::rma(yi = yi, vi = 1.36 / n[usable], method = "REML",
                      control = list(stepadj = 0.5, maxiter = 1000))
  influential <- stats::influence(fit)$is.infl

  # an unusually stable baseline is not a problem, so flag only the high ones
  flagged[usable] <- influential & yi > as.numeric(fit$beta)
  flagged
}
