# How often do different checks flag a participant's baseline as having a trend?
#
# `slope` is the true change per timepoint, in SDs of the scores within a phase. 0 is no trend, so flags are false alarms.
# All checks except "either" look only for a trend in the direction of improvement, here upwards.
#
# - wwc: What Works Clearinghouse (2022). Nonoverlap of the last three scores with all earlier ones is above .85.
# - wwc_either: the same, in either direction
# - rank_0.5: the slope of the ranked scores (`trend_A` of sced_analysis()) is above 0.5, sced's former example of a cutoff
# - rank_ci: the lower limit of the 95% interval of `trend_A` is above 0
# - kendall: Kendall's test of scores and time, one-sided, p < .05
#
# Usage: Rscript baseline_trend_detection.R 4000    (less than a minute; writes baseline_trend_detection.csv)

n_sims <- as.integer(commandArgs(TRUE)[1])
set.seed(1)

nap <- function(x) {
  last <- length(x) - 2:0
  d <- outer(x[last], x[-last], "-")
  mean((d > 0) + (d == 0) / 2)
}
check <- function(x) {
  n <- length(x)
  time <- seq_len(n)
  r <- cor(rank(x), time)
  overlap <- nap(x)
  c(wwc = overlap > .85, wwc_either = max(overlap, 1 - overlap) > .85, rank_0.5 = r > 0.5,
    rank_ci = r - qt(.975, n - 2) * sqrt((1 - r^2) / (n - 2)) > 0,
    kendall = cor.test(x, time, method = "kendall", alternative = "greater", exact = TRUE)$p.value < .05)
}

conditions <- expand.grid(scores = c(4, 5, 6, 8, 10, 15), slope = c(0, 0.05, 0.1, 0.2), autocorrelation = c(0, 0.3))
results <- do.call(rbind, parallel::mclapply(seq_len(nrow(conditions)), function(i) {
  with(conditions[i, ], {
    set.seed(i)
    flags <- replicate(n_sims, {
      e <- rnorm(scores) * c(1, rep(sqrt(1 - autocorrelation^2), scores - 1))
      check(as.numeric(stats::filter(e, autocorrelation, method = "recursive")) + slope * seq_len(scores))
    })
    data.frame(conditions[i, ], t(rowMeans(flags)))
  })
}, mc.cores = 4))
write.csv(results, "baseline_trend_detection.csv", row.names = FALSE)
print(round(results, 2))
