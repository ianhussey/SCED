# What happens to the results of sced_multilevel() if participants with a baseline trend are left out?
#
# Multiple baseline studies of 20 timepoints, with starts between 6 and 16 assigned at random. Errors have an SD of 1 and an
# autocorrelation of 0.2, baselines an SD of 1, and true effects an SD of 0.4. Changes that have nothing to do with the
# intervention:
# - none
# - shared: everyone improves by 0.05 per timepoint
# - differs: each participant has their own trend, with a mean of 0.05 and an SD of 0.05, so 1 point over the study on average
# - early: a third of participants improve by 0.2 per timepoint, but only until timepoint 6; the others don't
#
# `keep` analyses everyone, `exclude` leaves out those with a baseline trend towards improvement by the What Works
# Clearinghouse's check, and `either` reports whichever of the two is significant. Studies that have fewer than three
# participants left cannot be analysed. The comparison is of the same studies.
#
# Usage: Rscript baseline_trend_exclusion.R 400    (about 15 minutes on 4 cores; writes baseline_trend_exclusion.csv)

library(sced)
n_sims <- as.integer(commandArgs(TRUE)[1])
starts <- list("4" = c(6, 9, 13, 16), "6" = c(6, 8, 10, 12, 14, 16))

nap <- function(x) {
  last <- length(x) - 2:0
  d <- outer(x[last], x[-last], "-")
  mean((d > 0) + (d == 0) / 2)
}

simulate_study <- function(k, effect, change) {
  start <- sample(starts[[as.character(k)]])
  do.call(rbind, lapply(seq_len(k), function(i) {
    time <- 1:20
    other <- switch(change, none = 0 * time, shared = 0.05 * time, differs = rnorm(1, 0.05, 0.05) * time,
                    early = 0.2 * pmin(time, 6) * (runif(1) < 1 / 3))
    data.frame(Participant = i, Timepoint = time, Condition = ifelse(time >= start[i], "B", "A"),
               Score = simulate_data(1, 20, 0, autocorrelation = 0.2)$Score + rnorm(1) + other +
                 rnorm(1, effect, 0.4) * (time >= start[i]))
  }))
}

one <- function(k, effect, change, time) {
  data <- simulate_study(k, effect, change)
  a <- data[data$Condition == "A", ]
  trend <- tapply(a$Score, a$Participant, nap) > .85
  kept <- data[!trend[as.character(data$Participant)], ]
  fit <- function(d) unlist(sced_multilevel(d, time = time)$effect[c("estimate", "p", "ci_lwr", "ci_upr")])
  all <- fit(data)
  some <- if (sum(!trend) < 3) rep(NA, 4) else if (any(trend)) fit(kept) else all
  c(flagged = mean(trend), all = all, some = some)
}

conditions <- expand.grid(k = c(4, 6), effect = c(0, 1), change = c("none", "shared", "differs", "early"),
                          time = "linear", stringsAsFactors = FALSE)
conditions <- rbind(conditions, transform(conditions[conditions$k == 6, ], time = "none"))
RNGkind("L'Ecuyer-CMRG")
set.seed(3)
results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(i) {
  x <- conditions[i, ]
  runs <- do.call(rbind, parallel::mclapply(seq_len(n_sims), function(j) {
    tryCatch(one(x$k, x$effect, x$change, x$time), error = function(e) NULL)
  }, mc.cores = 4))
  ok <- runs[!is.na(runs[, "some.p"]), , drop = FALSE]
  summary <- function(who) {
    get <- function(what) ok[, paste0(who, ".", what)]
    c(bias = mean(get("estimate")) - x$effect, rmse = sqrt(mean((get("estimate") - x$effect)^2)),
      significant = mean(get("p") <= .05), covered = mean(get("ci_lwr") <= x$effect & x$effect <= get("ci_upr")))
  }
  data.frame(x, studies = nrow(runs), flagged = mean(runs[, "flagged"]), any_flagged = mean(runs[, "flagged"] > 0),
             too_few_left = mean(is.na(runs[, "some.p"])), t(c(keep = summary("all"), exclude = summary("some"))),
             either_significant = mean(ok[, "all.p"] <= .05 | ok[, "some.p"] <= .05))
}))
write.csv(results, "baseline_trend_exclusion.csv", row.names = FALSE)
print(round_df(results, 3))
