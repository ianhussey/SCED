# How many participants and timepoints does a multiple baseline study need?
#
# Uses sced_power(). Everyone starts the intervention at a different timepoint, spread evenly over the middle half of
# the study. The mean effect is 1 SD, true effects and baselines vary between participants with SDs of 0.5 and 1,
# autocorrelation is 0.2, and everyone's scores also rise by 1 SD over the study, regardless of the intervention.
#
# Usage: Rscript planning.R 400    (writes planning.csv)

library(sced)
invisible(loadNamespace("nlme"))

designs <- expand.grid(participants = c(4, 6, 8, 10), timepoints = c(20, 40))
n <- as.integer(commandArgs(TRUE)[1])

# the slowest designs first, so that the cores are used evenly
order <- order(-designs$participants * designs$timepoints)
results <- parallel::mclapply(order, function(i) {
  k <- designs$participants[i]
  timepoints <- designs$timepoints[i]
  baseline <- round(seq(timepoints / 4, 3 * timepoints / 4, length.out = k))
  cbind(designs[i, ],
        sced_power(k, baseline, timepoints - baseline, cohens_d = 1, trend = 1 / timepoints,
                   analysis = c("multilevel", "randomization"), n_studies = n, seed = i),
        row.names = NULL)
}, mc.cores = parallel::detectCores(), mc.preschedule = FALSE)

results <- do.call(rbind, results)
results <- results[order(results$analysis, results$timepoints, results$participants), ]
write.csv(format(results, digits = 3), "planning.csv", row.names = FALSE, quote = FALSE)
