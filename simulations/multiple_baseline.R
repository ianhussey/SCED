# How often do different analyses of a multiple baseline study find an effect, and how accurate are their estimates?
# Compares the package's meta-analysis, sced_multilevel(), and sced_randomization_test().
#
# There are 20 timepoints. Phase B starts at different timepoints between 6 and 16 for each participant, assigned at
# random, or at 11 for everyone in the conditions called "same start". Errors have an SD of 1, participants' baselines
# an SD of 1, and participants' true effects an SD of 0.4.
#
# Percentages are of p <= .05. For the multilevel models, "kr" uses the Kenward-Roger method, which is what
# sced_multilevel() reports, "nlme" uses nlme's own degrees of freedom, and "k1" uses the number of participants - 1.
#
# Usage: Rscript multiple_baseline.R 400    (about 10 minutes on 4 cores; writes multiple_baseline.csv)

library(sced)
# load these once, and not again in each parallel process
invisible(lapply(c("nlme", "metafor", "dplyr", "tidyr"), loadNamespace))

timepoints <- 20
starts <- list("4" = c(6, 9, 13, 16), "6" = c(6, 8, 10, 12, 14, 16))

simulate_study <- function(k, effect, recovery, event, autocorrelation, staggered) {
  start <- if (staggered) sample(starts[[as.character(k)]]) else rep(11, k)
  do.call(rbind, lapply(seq_len(k), function(i) {
    time <- seq_len(timepoints)
    in_b <- time >= start[i]
    errors <- simulate_data(1, timepoints, 0, autocorrelation = autocorrelation)$Score
    data.frame(Participant = i, Timepoint = time, Condition = ifelse(in_b, "B", "A"),
               Score = errors + rnorm(1) + recovery * time + event * (time >= 11) + rnorm(1, effect, 0.4) * in_b)
  }))
}

# the same calculation as sced_analysis() followed by sced_meta_analysis(), without the bootstraps
meta_p <- function(data) {
  effects <- do.call(rbind, lapply(split(data, data$Participant), function(x) {
    a <- x$Score[x$Condition == "A"]
    b <- x$Score[x$Condition == "B"]
    df <- length(a) + length(b) - 2
    g <- sced:::hedges_correction(df) * (mean(b) - mean(a)) /
      sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / df)
    data.frame(Participant = x$Participant[1], n_A = length(a), n_B = length(b), hedges_g = g)
  }))
  v <- sced:::hedges_g_variance(mean(effects$hedges_g), effects$n_A, effects$n_B)
  metafor::rma(effects$hedges_g, v, test = "knha", control = list(stepadj = 0.5, maxiter = 1000))$pval
}

analyse <- function(data, staggered, true_effect) {
  models <- if (staggered) c("none", "linear", "calendar") else c("none", "linear")
  multilevel <- lapply(c(none = "none", linear = "linear", calendar = "calendar"), function(time) {
    missing <- c(estimate = NA, covered = NA, kr = NA, nlme = NA, k1 = NA)
    if (!time %in% models) return(missing)
    tryCatch({
      fit <- sced_multilevel(data, time = time)
      row <- summary(fit$model_fit)$tTable["ConditionB", ]
      c(estimate = fit$effect$estimate,
        covered = fit$effect$ci_lwr <= true_effect && fit$effect$ci_upr >= true_effect,
        kr = fit$effect$p,
        nlme = row[["p-value"]],
        k1 = 2 * pt(-abs(row[["t-value"]]), fit$effect$k - 1))
    }, error = function(e) missing)
  })
  c(meta = tryCatch(meta_p(data), error = function(e) NA), unlist(multilevel),
    randomization = if (staggered) sced_randomization_test(data)$p else NA)
}

conditions <- rbind(
  data.frame(name = "no change", effect = 0, recovery = 0, event = 0, staggered = TRUE),
  data.frame(name = "recovery", effect = 0, recovery = 0.08, event = 0, staggered = TRUE),
  data.frame(name = "event", effect = 0, recovery = 0, event = 1, staggered = TRUE),
  data.frame(name = "event, same start", effect = 0, recovery = 0, event = 1, staggered = FALSE),
  data.frame(name = "effect", effect = 1, recovery = 0, event = 0, staggered = TRUE))
conditions <- merge(merge(conditions, data.frame(autocorrelation = c(0, 0.4))), data.frame(k = c(4, 6)))

n <- as.integer(commandArgs(TRUE)[1])
RNGkind("L'Ecuyer-CMRG")
set.seed(1)

results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(i) {
  condition <- conditions[i, ]
  runs <- do.call(rbind, parallel::mclapply(seq_len(n), function(run) {
    data <- simulate_study(condition$k, condition$effect, condition$recovery, condition$event,
                           condition$autocorrelation, condition$staggered)
    analyse(data, condition$staggered, condition$effect)
  }, mc.cores = parallel::detectCores()))
  is_p <- !grepl("estimate|covered", colnames(runs))
  runs_summarised <- runs
  runs_summarised[, is_p] <- 100 * (runs[, is_p] <= .05)
  runs_summarised[, grepl("covered", colnames(runs))] <- 100 * runs[, grepl("covered", colnames(runs))]
  summaries <- colMeans(runs_summarised, na.rm = TRUE)
  data.frame(condition, t(round(summaries, 2)), failed = mean(is.na(runs[, "none.kr"])))
}))

write.csv(results, "multiple_baseline.csv", row.names = FALSE)
