# Internal helpers. None of these are exported.

# Check that `data` has the structure that the package requires, and return the
# four relevant columns with incomplete rows removed, Condition as a character
# vector, and rows sorted by timepoint within participant. Also adds the column
# Phase, which numbers the phases of each condition, e.g., A1, B1, A2, B2.
# Follow-up scores have Condition and Phase "FU". They are left out, unless `followup` is TRUE.
check_sced_data <- function(data, followup = FALSE) {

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

  warn_arm_ignored(data)

  data <- data |>
    dplyr::ungroup() |>
    dplyr::select(dplyr::all_of(required)) |>
    dplyr::mutate(Condition = recode_followup(as.character(Condition)))

  n_incomplete <- sum(!stats::complete.cases(data))
  if (n_incomplete > 0) {
    message(n_incomplete, " row(s) with missing values were removed.")
    data <- tidyr::drop_na(data)
  }

  unknown_conditions <- setdiff(unique(data$Condition), c("A", "B", "FU"))
  if (length(unknown_conditions) > 0) {
    stop("`Condition` must contain only \"A\" and \"B\", and \"FU\" for a follow-up. Also found: ",
         paste(unknown_conditions, collapse = ", "), ". ",
         "If participants had several phases of each, as in an ABAB design, still use only \"A\" and \"B\". ",
         "The phases are numbered for you.", call. = FALSE)
  }

  data <- data |>
    dplyr::arrange(Participant, Timepoint) |>
    dplyr::group_by(Participant) |>
    dplyr::mutate(Phase = number_phases(Condition),
                  not_last = Condition == "FU" & rev(cumsum(rev(Condition != "FU"))) > 0) |>
    dplyr::ungroup()

  if (any(data$not_last)) {
    stop("The follow-up (\"FU\") must come after all of a participant's scores in phases A and B. Check participant(s): ",
         paste(unique(data$Participant[data$not_last]), collapse = ", "), ".", call. = FALSE)
  }
  data$not_last <- NULL
  if (!followup && any(data$Condition == "FU")) {
    message(sum(data$Condition == "FU"), " follow-up score(s) are not part of this analysis. Use sced_followup() for them.")
    data <- data[data$Condition != "FU", ]
  }

  phases <- data |>
    dplyr::group_by(Participant) |>
    dplyr::summarize(both = all(c("A", "B") %in% Condition),
                     starts_with_b = Condition[1] == "B",
                     # a phase this short suggests an error in the data, or a design that alternates quickly
                     single = dplyr::n_distinct(Phase[Condition != "FU"]) > 2 && min(table(Phase[Condition != "FU"])) == 1,
                     duplicated = any(duplicated(Timepoint)),
                     .groups = "drop")

  if (nrow(phases) == 0) {
    stop("`data` contains no complete rows.", call. = FALSE)
  }
  if (!all(phases$both)) {
    stop("Every participant must have data in both phase A and phase B. Check participant(s): ",
         paste(phases$Participant[!phases$both], collapse = ", "), ".", call. = FALSE)
  }
  if (any(phases$starts_with_b)) {
    warning("The first timepoint should be in phase A, the baseline. Check the timepoints of participant(s): ",
            paste(phases$Participant[phases$starts_with_b], collapse = ", "), ".", call. = FALSE)
  }
  if (any(phases$single)) {
    warning("Some phases have only one timepoint. This can be an error in `Condition` or `Timepoint`. ",
            "Designs that alternate between conditions from one timepoint to the next are not supported. ",
            "Check participant(s): ", paste(phases$Participant[phases$single], collapse = ", "), ".", call. = FALSE)
  }
  if (any(phases$duplicated)) {
    warning("Some timepoints are duplicated within participant(s): ",
            paste(phases$Participant[phases$duplicated], collapse = ", "), ".", call. = FALSE)
  }

  data
}


# "FU" for the usual ways to write that a score is from the follow-up
recode_followup <- function(condition) {
  ifelse(grepl("^\\s*(fu|follow[ _-]?up)\\s*$", condition, ignore.case = TRUE), "FU", condition)
}


# Names of the phases, e.g., A1, B1, A2, B2, from the condition at each consecutive timepoint. The follow-up has no number.
number_phases <- function(condition) {
  runs <- rle(condition)
  runs$values <- ifelse(runs$values == "FU", "FU",
                        paste0(runs$values, stats::ave(seq_along(runs$values), runs$values, FUN = seq_along)))
  inverse.rle(runs)
}


# Evaluate `code` with a fixed seed and then put the user's random number
# generator back as it was. If `seed` is NULL the generator is used as is.
with_local_seed <- function(seed, code) {
  if (is.null(seed)) {
    return(force(code))
  }
  withr::with_seed(seed, code)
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
  formatC(roundwork::round_ties_away(x, digits), digits = digits, format = "f")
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


# Hedges' g for one case, or NA with a warning where it cannot be calculated
hedges_g_estimate <- function(score, condition, participant = "") {

  # no change at all between any two timepoints
  if (length(unique(score)) == 1) {
    return(0)
  }

  a <- score[condition == "A"]
  b <- score[condition == "B"]
  df <- length(score) - 2
  sum_of_squares <- sum((a - mean(a))^2) + sum((b - mean(b))^2)
  if (df < 2 || isTRUE(all.equal(sum_of_squares, 0))) {
    warning("Hedges' g cannot be calculated for participant ", participant,
            ", as scores do not vary within phases or there are too few of them.", call. = FALSE)
    return(NA_real_)
  }

  hedges_correction(df) * (mean(b) - mean(a)) / sqrt(sum_of_squares / df)
}


# Hedges' g with its large sample standard error and noncentral t interval, for one case
hedges_g_analytic <- function(score, condition, participant = "") {

  result <- data.frame(hedges_g = hedges_g_estimate(score, condition, participant), hedges_g_se = NA_real_,
                       hedges_g_ci_lwr = NA_real_, hedges_g_ci_upr = NA_real_)
  if (is.na(result$hedges_g) || length(unique(score)) == 1) {
    return(result)
  }

  n_a <- sum(condition == "A")
  n_b <- sum(condition == "B")
  df <- n_a + n_b - 2
  scale <- sqrt(1 / n_a + 1 / n_b)
  limits <- noncentral_t_limits(result$hedges_g / hedges_correction(df) / scale, df) * scale

  result$hedges_g_se <- sqrt(hedges_g_variance(result$hedges_g, n_a, n_b))
  result$hedges_g_ci_lwr <- limits[1]
  result$hedges_g_ci_upr <- limits[2]
  result
}


# Ruscio's A for one case, with an unbiased estimate of its variance (Sen, 1967; Mee, 1990) and Newcombe's (2006)
# method 5 interval. For the variance, A is kept half a pair away from 0 and 1, so that it is not zero there.
ruscios_A_analytic <- function(score, condition) {

  a <- score[condition == "A"]
  b <- score[condition == "B"]
  n_a <- length(a)
  n_b <- length(b)
  wins <- (outer(a, b, "<") + outer(a, b, "<=")) / 2
  A <- mean(wins)

  se <- NA_real_
  if (n_a > 1 && n_b > 1) {
    A_inner <- min(max(A, 0.5 / (n_a * n_b)), 1 - 0.5 / (n_a * n_b))
    variance <- (A_inner * (1 - A_inner) + n_b * mean((rowMeans(wins) - A)^2) + n_a * mean((colMeans(wins) - A)^2) -
                   2 * mean((wins - A)^2)) / ((n_a - 1) * (n_b - 1))
    se <- sqrt(max(variance, 0))
  }

  limits <- newcombe_limits(A, n_a, n_b)
  data.frame(ruscios_A = A, ruscios_A_se = se, ruscios_A_ci_lwr = limits[1], ruscios_A_ci_upr = limits[2])
}


# 95% interval for Ruscio's A: the values that the estimate does not differ from, using the variance at each value.
# The variance is zero at 0 and 1, so these also solve the equation when the estimate is 0 or 1. Searching up to
# slightly inside them finds the other solution, which is the limit.
newcombe_limits <- function(A, n_a, n_b) {
  z <- stats::qnorm(0.975)
  excess <- function(x) (A - x)^2 - z^2 * ruscios_A_variance(x, n_a, n_b)
  find <- function(from, to) stats::uniroot(excess, c(from, to), tol = 1e-9)$root
  edge <- 1e-9
  c(if (A < edge) 0 else find(0, min(A, 1 - edge)),
    if (A > 1 - edge) 1 else find(max(A, edge), 1))
}


# Hedges' g with a bootstrapped standard error and BCa interval, for one case
hedges_g_boot <- function(score, condition, n_boots, participant = "") {

  result <- data.frame(hedges_g = hedges_g_estimate(score, condition, participant), hedges_g_se = NA_real_,
                       hedges_g_ci_lwr = NA_real_, hedges_g_ci_upr = NA_real_)
  if (is.na(result$hedges_g) || length(unique(score)) == 1) {
    return(result)
  }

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


# Whether results should be inverted so that positive values are improvements. `improvement` is NULL, "higher" or
# "lower". `invert` is the deprecated argument `invert_effect_sizes`, whose TRUE is the same as "lower".
lower_is_improvement <- function(improvement, invert = FALSE) {
  if (!is.null(improvement)) {
    improvement <- match.arg(improvement, c("higher", "lower"))
  }
  if (!is.logical(invert) || length(invert) != 1 || is.na(invert)) {
    stop("`invert_effect_sizes` must be TRUE or FALSE.", call. = FALSE)
  }
  if (invert) {
    if (identical(improvement, "higher")) {
      stop("`invert_effect_sizes = TRUE` contradicts `improvement = \"higher\"`. Use only `improvement`.", call. = FALSE)
    }
    warning("`invert_effect_sizes` is deprecated. Use `improvement = \"lower\"` instead.", call. = FALSE)
  }
  invert || identical(improvement, "lower")
}


# Warn if a column seems to say which arm of a trial each participant was in, because it is not used, and all
# participants are analysed as one group. `data` needs the column Participant.
warn_arm_ignored <- function(data) {
  data <- as.data.frame(data)
  arm_names <- c("arm", "studyarm", "trialarm", "treatmentarm", "group", "treatmentgroup", "studygroup", "treatment",
                 "allocation")
  is_arm <- vapply(names(data), function(name) {
    if (!gsub("[^a-z]", "", tolower(name)) %in% arm_names) return(FALSE)
    arms <- unique(data.frame(Participant = as.character(data$Participant), Arm = trimws(as.character(data[[name]]))))
    arms <- arms[stats::complete.cases(arms) & nzchar(arms$Arm), ]
    # more than one arm, and each participant in only one of them
    length(unique(arms$Arm)) > 1 && !anyDuplicated(arms$Participant)
  }, logical(1))

  if (any(is_arm)) {
    warning("The column `", names(data)[is_arm][1], "` is ignored, and all participants are analysed as one group. ",
            "If it says who was in an intervention or a control group, the results average the two groups together, ",
            "and do not estimate the effect of the intervention. To compare the groups, see ",
            "https://ianhussey.github.io/sced/articles/estimating-efficacy.html", call. = FALSE)
  }
}
