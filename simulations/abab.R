# How often does sced_multilevel() find an effect in an ABAB study in which all participants change phase together?
#
# There are 20 timepoints, in four phases of 5. Errors have an SD of 1, participants' baselines an SD of 1, and
# participants' true effects an SD of 0.4. "recovery" adds 0.08 per timepoint, and "event" raises everyone's scores by 1
# from the timepoint at which the intervention is first introduced. Percentages are of p <= .05.
#
# Usage: Rscript abab.R 400    (a few minutes on 4 cores; writes abab.csv)

library(sced)
invisible(loadNamespace("nlme"))

simulate_study <- function(k, effect, recovery, event, autocorrelation) {
  do.call(rbind, lapply(seq_len(k), function(i) {
    data <- simulate_data(1, 5, 5, cohens_d = 0, autocorrelation = autocorrelation, design = "ABAB")
    data$Participant <- i
    data$Score <- data$Score + rnorm(1) + recovery * data$Timepoint + event * (data$Timepoint >= 6) +
      rnorm(1, effect, 0.4) * (data$Condition == "B")
    data
  }))
}

analyse <- function(data, true_effect) {
  unlist(lapply(c(none = "none", linear = "linear"), function(time) {
    tryCatch({
      effect <- sced_multilevel(data, time = time)$effect
      c(estimate = effect$estimate, significant = 100 * (effect$p <= .05),
        covered = 100 * (effect$ci_lwr <= true_effect && effect$ci_upr >= true_effect))
    }, error = function(e) c(estimate = NA, significant = NA, covered = NA))
  }))
}

conditions <- rbind(
  data.frame(name = "no change", effect = 0, recovery = 0, event = 0),
  data.frame(name = "recovery", effect = 0, recovery = 0.08, event = 0),
  data.frame(name = "event", effect = 0, recovery = 0, event = 1),
  data.frame(name = "effect", effect = 1, recovery = 0, event = 0))
conditions <- merge(merge(conditions, data.frame(autocorrelation = c(0, 0.4))), data.frame(k = c(4, 6)))

n <- as.integer(commandArgs(TRUE)[1])
RNGkind("L'Ecuyer-CMRG")
set.seed(1)

results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(i) {
  condition <- conditions[i, ]
  runs <- do.call(rbind, parallel::mclapply(seq_len(n), function(run) {
    data <- simulate_study(condition$k, condition$effect, condition$recovery, condition$event,
                           condition$autocorrelation)
    analyse(data, condition$effect)
  }, mc.cores = parallel::detectCores()))
  data.frame(condition, t(round(colMeans(runs, na.rm = TRUE), 2)), failed = mean(is.na(runs[, "none.estimate"])))
}))

write.csv(results, "abab.csv", row.names = FALSE)
