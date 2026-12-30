# Simulations of sced_autocorrelation() and sced_sensitivity(), for the "Analytic choices" article.
# Run from the package's root folder. Takes about three minutes on four cores.

devtools::load_all(quiet = TRUE)
library(parallel)
Sys.setenv(OPENBLAS_NUM_THREADS = 1)

cores <- 4
RNGkind("L'Ecuyer-CMRG")
set.seed(42)

effect <- 1.5

simulate_study <- function(i, n, true) {
  # the same scores, without and with an effect
  null <- simulate_data(6, n, n, cohens_d = 0, autocorrelation = true)
  pooled <- sced_autocorrelation(null)
  first <- null[null$Participant == 1, ]
  individual <- sced_autocorrelation(first)$autocorrelation
  with_effect <- first$Score + effect * (first$Condition == "B")

  # results for one participant, given an assumed autocorrelation
  check <- function(assumed) {
    x <- gls_effect(with_effect, first$Condition, assumed)
    c(false_positive = gls_effect(first$Score, first$Condition, assumed)$p <= 0.05,
      g = x$hedges_g,
      coverage = isTRUE(x$hedges_g_ci_lwr <= effect && x$hedges_g_ci_upr >= effect))
  }

  c(pooled = pooled$autocorrelation,
    pooled_coverage = pooled$autocorrelation_ci_lwr <= true && pooled$autocorrelation_ci_upr >= true,
    individual = individual, individual_squared = individual^2,
    zero = check(0), true = check(true), individual_estimate = check(individual),
    pooled_estimate = check(pooled$autocorrelation))
}

conditions <- expand.grid(timepoints_per_phase = c(5, 10, 20), true_autocorrelation = c(0, 0.2, 0.4, 0.6))
results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(j) {
  x <- conditions[j, ]
  simulate_study(0, n = x$timepoints_per_phase, true = 0) # fill the cache before forking
  runs <- mclapply(1:1000, simulate_study, n = x$timepoints_per_phase, true = x$true_autocorrelation,
                   mc.cores = cores)
  m <- colMeans(do.call(rbind, runs))
  m["individual_squared"] <- sqrt(m["individual_squared"] - m["individual"]^2)
  names(m)[names(m) == "individual_squared"] <- "individual_sd"
  m
}))
write.csv(cbind(conditions, round(results, 3)), "simulations/autocorrelation_methods.csv", row.names = FALSE)
