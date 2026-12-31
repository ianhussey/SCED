# How well does sced_followup() estimate the mean change from baseline to follow-up, with and without adjusting for time?
# Scores change over time in one of three ways: not at all, in a straight line that continues until the follow-up, or in a
# straight line that stops when the study ends. The effect is at once, or builds up over the first 8 timepoints of phase B.
# Takes about two minutes on 4 cores.
library(sced)

simulate_followup <- function(k, n_followup, trend, gradual, total = 24, gap = 12, change = 1, lost = 0.5,
                              sd_level = 0.7, sd_change = 0.4, ar = 0.2, per_timepoint = 0.03) {
  starts <- rep(c(8, 11, 14, 17), length.out = k)
  do.call(rbind, lapply(seq_len(k), function(i) {
    time <- c(seq_len(total), total + gap + seq_len(n_followup))
    condition <- ifelse(time > total, "FU", ifelse(time > starts[i], "B", "A"))
    # autocorrelated errors with the gap in time
    errors <- as.numeric(stats::arima.sim(list(ar = ar), max(time), sd = sqrt(1 - ar^2)))[time]
    over_time <- per_timepoint * switch(trend, none = 0, linear = time, stops = pmin(time, total))
    own <- rnorm(1, change, sd_change)
    in_b <- if (gradual) pmin((time - starts[i]) / 8, 1) else 1
    data.frame(Participant = i, Timepoint = time, Condition = condition,
               Score = rnorm(1, 0, sd_level) + errors + over_time + own * in_b * (condition == "B") +
                 (own - rnorm(1, lost, sd_change)) * (condition == "FU"))
  }))
}

truth <- 0.5
conditions <- expand.grid(k = c(4, 8), n_followup = c(1, 3), trend = "none", gradual = FALSE, stringsAsFactors = FALSE)
conditions <- rbind(conditions, expand.grid(k = 8, n_followup = 3, trend = c("linear", "stops"), gradual = FALSE,
                                            stringsAsFactors = FALSE),
                    data.frame(k = 8, n_followup = 3, trend = "none", gradual = TRUE))
n_studies <- 200
RNGkind("L'Ecuyer-CMRG")
set.seed(42)
results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(row) {
  studies <- do.call(rbind, parallel::mclapply(seq_len(n_studies), function(i) {
    condition <- conditions[row, ]
    data <- simulate_followup(condition$k, condition$n_followup, condition$trend, condition$gradual)
    do.call(rbind, lapply(c("none", "linear"), function(time) {
      effect <- tryCatch(sced_followup(data, time = time)$effect, error = function(e) NULL)
      if (is.null(effect) || is.na(effect$ci_lwr)) return(NULL)
      data.frame(time = time, estimate = effect$estimate, width = effect$ci_upr - effect$ci_lwr,
                 covered = effect$ci_lwr <= truth & effect$ci_upr >= truth)
    }))
  }, mc.cores = 4))
  summary <- aggregate(cbind(estimate, width, covered) ~ time, studies, mean)
  cbind(conditions[row, ], summary, truth = truth, studies = as.vector(table(studies$time)[summary$time]), row.names = NULL)
}))
print(results, digits = 2)
write.csv(results, "simulations/followup.csv", row.names = FALSE)
