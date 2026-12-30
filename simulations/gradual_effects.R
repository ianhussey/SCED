# What happens to sced_multilevel() and sced_randomization_test() if effects build up gradually, and does
# effect = "gradual" help?
#
# There are 20 timepoints. Phase B starts at different, randomly assigned timepoints between 6 and 16. Errors have an SD
# of 1 and an autocorrelation of 0.2, participants' baselines an SD of 1, and everyone recovers by 0.05 per timepoint.
# The full effect is 1.5 on average, with an SD between participants of 0.5, or 0 for everyone in the condition without an
# effect. `buildup` is the number of timepoints until it is reached. `truth` is the mean change over phase B in each
# simulated study, averaged across its participants.
#
# Usage: Rscript gradual_effects.R 400    (a few minutes on 4 cores; writes gradual_effects.csv)

library(sced)

starts <- list("4" = c(6, 9, 13, 16), "6" = c(6, 8, 10, 12, 14, 16))
models <- expand.grid(time = c("linear", "calendar"), effect = c("immediate", "gradual"), stringsAsFactors = FALSE)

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
  rows <- lapply(seq_len(nrow(models)), function(i) {
    effect <- tryCatch(sced_multilevel(study$data, time = models$time[i], effect = models$effect[i])$effect,
                       error = function(e) data.frame(estimate = NA, ci_lwr = NA, ci_upr = NA, p = NA))
    data.frame(analysis = paste(models$time[i], models$effect[i]), truth = study$truth, estimate = effect$estimate,
               covered = effect$ci_lwr <= study$truth & study$truth <= effect$ci_upr, significant = effect$p <= .05)
  })
  test <- data.frame(analysis = "randomization test", truth = study$truth, estimate = NA, covered = NA,
                     significant = sced_randomization_test(study$data)$p <= .05)
  do.call(rbind, c(rows, list(test)))
}

conditions <- merge(data.frame(size = c(0, 1.5, 1.5, 1.5), buildup = c(1, 1, 5, 10)), data.frame(k = c(4, 6)))
n <- as.integer(commandArgs(TRUE)[1])
RNGkind("L'Ecuyer-CMRG")
set.seed(1)

results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(i) {
  condition <- conditions[i, ]
  runs <- do.call(rbind, parallel::mclapply(seq_len(n), function(j) {
    analyse(simulate_study(condition$k, condition$size, condition$buildup))
  }, mc.cores = 4))
  do.call(rbind, lapply(split(runs, runs$analysis), function(x) {
    data.frame(condition, analysis = x$analysis[1], truth = mean(x$truth), estimate = mean(x$estimate, na.rm = TRUE),
               covered = mean(x$covered, na.rm = TRUE), significant = mean(x$significant, na.rm = TRUE),
               failed = if (x$analysis[1] == "randomization test") 0 else mean(is.na(x$estimate)))
  }))
}))
rownames(results) <- NULL
write.csv(results, "gradual_effects.csv", row.names = FALSE)
print(round_df(results, 2))
