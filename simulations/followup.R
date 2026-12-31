# How often do the intervals of sced_followup() contain the true mean change, if participants are measured once or three
# times at follow-up? There is no change over time, so this checks only the statistics. Takes less than a minute on 4 cores.
library(sced)

simulate_followup <- function(k, n_followup, a = 10, b = 10, gap = 12, change = 1, lost = 0.5, sd_level = 0.7,
                              sd_change = 0.4, ar = 0.2) {
  do.call(rbind, lapply(seq_len(k), function(i) {
    time <- c(seq_len(a + b), a + b + gap + seq_len(n_followup))
    condition <- rep(c("A", "B", "FU"), c(a, b, n_followup))
    # autocorrelated errors with the gap in time
    errors <- as.numeric(stats::arima.sim(list(ar = ar), max(time), sd = sqrt(1 - ar^2)))[time]
    own <- rnorm(1, change, sd_change)
    data.frame(Participant = i, Timepoint = time, Condition = condition,
               Score = rnorm(1, 0, sd_level) + errors + own * (condition == "B") +
                 (own - rnorm(1, lost, sd_change)) * (condition == "FU"))
  }))
}

truth <- c(`A to FU` = 0.5, `B to FU` = -0.5)
conditions <- expand.grid(k = c(4, 8), n_followup = c(1, 3))
n_studies <- 300
RNGkind("L'Ecuyer-CMRG")
set.seed(42)
results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(row) {
  studies <- parallel::mclapply(seq_len(n_studies), function(i) {
    data <- simulate_followup(conditions$k[row], conditions$n_followup[row])
    effect <- tryCatch(sced_followup(data)$effect, error = function(e) NULL)
    if (is.null(effect) || anyNA(effect$ci_lwr)) return(NULL)
    data.frame(comparison = effect$comparison, estimate = effect$estimate,
               covered = effect$ci_lwr <= truth[effect$comparison] & effect$ci_upr >= truth[effect$comparison])
  }, mc.cores = 4)
  studies <- do.call(rbind, studies)
  summary <- aggregate(cbind(estimate, covered) ~ comparison, studies, mean)
  cbind(conditions[row, ], summary, truth = truth[summary$comparison], studies = nrow(studies) / 2, row.names = NULL)
}))
print(results)
write.csv(results, "simulations/followup.csv", row.names = FALSE)
