# What happens if people fit both effect = "immediate" and effect = "gradual", and then choose between them?
#
# Two ways to choose: report whichever model is significant, or whichever has the lower AIC (after refitting with maximum
# likelihood, as REML likelihoods of models with different fixed effects can't be compared). The design is that of
# gradual_effects.R. Results are for time = "linear". `any_significant` also tries both ways to adjust for time, i.e.,
# four models.
#
# Usage: Rscript choosing_models.R 1000 400    (about 10 minutes on 4 cores; writes choosing_models.csv)

library(nlme)
library(sced)

starts <- list("4" = c(6, 9, 13, 16), "6" = c(6, 8, 10, 12, 14, 16))

simulate_study <- function(k, size, buildup) {
  baseline <- sample(starts[[as.character(k)]]) - 1
  effects <- if (size == 0) rep(0, k) else rnorm(k, size, 0.5)
  data <- simulate_data(k, baseline, 20 - baseline, cohens_d = 0, autocorrelation = 0.2, trend = 0.05, sd_baseline = 1)
  gained <- unlist(lapply(seq_len(k), function(i) {
    c(rep(0, baseline[i]), effects[i] * pmin(seq_len(20 - baseline[i]) / buildup, 1))
  }))
  data$Score <- data$Score + gained
  in_b <- data$Condition == "B"
  list(data = data, truth = mean(tapply(gained[in_b], data$Participant[in_b], mean)))
}

analyse <- function(study) {
  fit <- function(time, effect) sced_multilevel(study$data, time = time, effect = effect)
  models <- list(immediate = fit("linear", "immediate"), gradual = fit("linear", "gradual"))
  p <- sapply(models, function(x) x$effect$p)
  p_calendar <- c(fit("calendar", "immediate")$effect$p, fit("calendar", "gradual")$effect$p)
  aic <- sapply(models, function(x) AIC(update(x$model_fit, method = "ML")))
  chosen <- models[[which.min(aic)]]$effect
  data.frame(immediate = p[["immediate"]] <= .05, gradual = p[["gradual"]] <= .05, either_significant = any(p <= .05),
             any_significant = any(c(p, p_calendar) <= .05), aic_significant = chosen$p <= .05,
             aic_covered = chosen$ci_lwr <= study$truth & study$truth <= chosen$ci_upr,
             aic_chose_gradual = aic[["gradual"]] < aic[["immediate"]])
}

conditions <- merge(data.frame(size = c(0, 1.5, 1.5), buildup = c(1, 1, 10)), data.frame(k = c(4, 6)))
n_null <- as.integer(commandArgs(TRUE)[1])   # studies per condition without an effect
n_effect <- as.integer(commandArgs(TRUE)[2]) # and with an effect
RNGkind("L'Ecuyer-CMRG")
set.seed(2)

results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(i) {
  condition <- conditions[i, ]
  n <- if (condition$size == 0) n_null else n_effect
  runs <- do.call(rbind, parallel::mclapply(seq_len(n), function(j) {
    study <- simulate_study(condition$k, condition$size, condition$buildup)
    tryCatch(analyse(study), error = function(e) NULL)
  }, mc.cores = 4))
  data.frame(condition, studies = nrow(runs), t(colMeans(runs)))
}))
write.csv(results, "choosing_models.csv", row.names = FALSE)
print(round_df(results, 3))
