# Power of a randomized trial with two arms and many timepoints per phase, against one with a single timepoint.
#
# Scores have an SD of 1 across people within a phase, and the effect is in the same units. `stable` is the share of the
# variance that is stable differences between people, `r` the correlation between people's true levels in the two phases
# (in both arms), and `rho` the autocorrelation of the errors. The analysis is ANCOVA on each person's phase means.
#
# Usage: Rscript two_arm.R    (writes two_arm.csv, takes about a minute with 4 cores)

library(parallel)

# variance of the mean of m autocorrelated errors with variance 1
mean_variance <- function(m, rho) (m + 2 * sum((m - seq_len(m)) * rho^seq_len(m))) / m^2

# variance of people's phase B means, given their phase A means. m_a = 0: no baseline
residual_variance <- function(m_a, m_b, stable = .5, r = .7, rho = .3) {
  b <- stable + (1 - stable) * mean_variance(m_b, rho)
  if (m_a == 0) b else b - (r * stable)^2 / (stable + (1 - stable) * mean_variance(m_a, rho))
}

# people per arm for 80% power (normal approximation, with a correction for the t distribution)
people_needed <- function(d, variance) {
  ceiling(2 * variance * (qnorm(.975) + qnorm(.8))^2 / d^2 + qnorm(.975)^2 / 4)
}

power_formula <- function(n, d, variance) {
  df <- 2 * n - 3
  ncp <- d / sqrt(2 * variance / n)
  pt(-qt(.975, df), df, ncp) + pt(qt(.975, df), df, ncp, lower.tail = FALSE)
}

# p value of one simulated trial. `sd_extra`: extra variation in the change of the intervention arm
ancova_p <- function(n_control, n_intervention, m, d, sd_extra = 0, stable = .5, r = .7, rho = .3) {
  k <- n_control + n_intervention
  arm <- rep(0:1, c(n_control, n_intervention))
  level_a <- rnorm(k, 0, sqrt(stable))
  level_b <- r * level_a + rnorm(k, 0, sqrt(stable * (1 - r^2))) + arm * (d + rnorm(k, 0, sd_extra))
  errors <- matrix(rnorm(k * 2 * m), k)
  for (j in seq_len(2 * m)[-1]) errors[, j] <- rho * errors[, j - 1] + sqrt(1 - rho^2) * errors[, j]
  errors <- errors * sqrt(1 - stable)
  a <- level_a + rowMeans(errors[, seq_len(m), drop = FALSE])
  b <- level_b + rowMeans(errors[, m + seq_len(m), drop = FALSE])
  summary(lm(b ~ a + arm))$coefficients["arm", 4]
}

# p values of the multilevel model in the article: with nlme's own degrees of freedom, and with people - 3
model_p <- function(n, m = 14, stable = .5, r = .7, rho = .3) {
  k <- 2 * n
  data <- do.call(rbind, lapply(seq_len(k), function(i) {
    level_a <- rnorm(1, 0, sqrt(stable))
    level_b <- r * level_a + rnorm(1, 0, sqrt(stable * (1 - r^2)))
    errors <- as.numeric(stats::filter(rnorm(2 * m) * c(1, rep(sqrt(1 - rho^2), 2 * m - 1)), rho, "recursive"))
    data.frame(id = i, time = seq_len(2 * m), phase_b = rep(0:1, each = m), treated = rep(c(0, i > n), each = m),
               score = errors * sqrt(1 - stable) + rep(c(level_a, level_b), each = m))
  }))
  tryCatch({
    fit <- nlme::lme(score ~ phase_b + treated, random = ~ phase_b | id, correlation = nlme::corAR1(form = ~ time | id),
                     data = data, control = nlme::lmeControl(opt = "optim", maxIter = 200, msMaxIter = 500))
    row <- summary(fit)$tTable["treated", ]
    c(row[["p-value"]], 2 * pt(-abs(row[["t-value"]]), k - 3))
  }, error = function(e) c(NA, NA))
}

RNGkind("L'Ecuyer-CMRG")
set.seed(1)
significant <- function(n_studies, p) {
  p <- do.call(cbind, mclapply(seq_len(n_studies), function(i) p(), mc.cores = 4))
  rowMeans(p < .05, na.rm = TRUE)
}
percent <- function(x) paste0(round(100 * x), "%")
results <- list()
add <- function(result, condition, value) {
  results[[length(results) + 1]] <<- data.frame(result, condition, value = as.character(value))
}

for (stable in c(.3, .5, .8)) for (m in c(1, 5, 14, 28, 1000)) {
  add("people per arm for 80% power, d = 0.5", paste0("stable variance ", stable, ", ", m, " per phase"),
      people_needed(.5, residual_variance(m, m, stable)))
}
add("people per arm for 80% power, d = 0.5", "stable variance 0.5, 1 in phase B, no baseline", people_needed(.5, residual_variance(0, 1)))
# the same true effect, of 0.6 SD of the stable differences, for a reliable questionnaire and a noisy item
for (x in list(c(.8, 1), c(.3, 14))) {
  add("same true effect, different measures", paste0("stable variance ", x[1], ", ", x[2], " per phase"),
      people_needed(.6 * sqrt(x[1]), residual_variance(x[2], x[2], x[1])))
}
for (buildup in c(1, 14, 28)) {
  size <- .5 * pmin(1:28 / buildup, 1)
  condition <- paste(buildup, "of 28 timepoints to full effect, 30 per arm,")
  add("power, formula", paste(condition, "1 per phase"), percent(power_formula(30, size[28], residual_variance(1, 1))))
  add("power, formula", paste(condition, "mean of phase B"), percent(power_formula(30, mean(size), residual_variance(28, 28))))
  add("power, formula", paste(condition, "mean of last 7"), percent(power_formula(30, mean(size[22:28]), residual_variance(28, 7))))
}
for (n in c(10, 20, 30, 50)) for (m in c(1, 5, 14, 28)) {
  add("power, simulated, d = 0.5", paste(n, "per arm,", m, "per phase"), percent(significant(4000, function() ancova_p(n, n, m, .5))))
}
add("power, simulated, d = 0.5", "56 per arm, 5 per phase", percent(significant(4000, function() ancova_p(56, 56, 5, .5))))
for (n in c(5, 10, 20)) {
  add("false positives, ANCOVA", paste(n, "per arm, 14 per phase"), percent(significant(4000, function() ancova_p(n, n, 14, 0))))
}
add("false positives, ANCOVA", "20 control, 10 intervention with changes that vary more", percent(significant(4000, function() ancova_p(20, 10, 14, 0, .6))))
for (n in c(5, 10, 20)) {
  p <- significant(400, function() model_p(n))
  add("false positives, multilevel model", paste(n, "per arm, nlme's degrees of freedom"), percent(p[1]))
  add("false positives, multilevel model", paste(n, "per arm, people - 3 degrees of freedom"), percent(p[2]))
}

write.csv(do.call(rbind, results), "two_arm.csv", row.names = FALSE)
