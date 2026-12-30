# Simulations behind the "Analytic choices" article. Run from the package's root folder.
# Takes about two minutes on four cores (uses forking, so set cores to 1 on Windows).

library(metafor)
library(parallel)

cores <- 4
RNGkind("L'Ecuyer-CMRG")
set.seed(42)

# 1. Meta-analysis: version 0.2's method vs. version 0.3's -----------------------------------------

# exact bias correction for Hedges' g
correction <- function(df) exp(lgamma(df / 2) - log(sqrt(df / 2)) - lgamma((df - 1) / 2))

# vectorised bootstrap standard error of g
boot_se <- function(a, b, n_boots = 500) {
  n <- length(a)
  a <- matrix(sample(a, n * n_boots, TRUE), n_boots)
  b <- matrix(sample(b, n * n_boots, TRUE), n_boots)
  ss <- rowSums((a - rowMeans(a))^2) + rowSums((b - rowMeans(b))^2)
  g <- correction(2 * n - 2) * (rowMeans(b) - rowMeans(a)) / sqrt(ss / (2 * n - 2))
  sd(g[is.finite(g)])
}

simulate_meta <- function(i, k, n, d, tau) {
  df <- 2 * n - 2
  cases <- vapply(rnorm(k, d, tau), function(delta) {
    a <- rnorm(n)
    b <- rnorm(n, delta)
    c(g = correction(df) * (mean(b) - mean(a)) / sqrt((var(a) + var(b)) / 2), se = boot_se(a, b))
  }, numeric(2))
  g <- cases["g", ]

  fit <- function(vi, test) {
    m <- suppressWarnings(rma(g, vi, test = test, control = list(stepadj = 0.5, maxiter = 1000)))
    c(m$beta, m$ci.lb <= d && m$ci.ub >= d)
  }
  c(fit(cases["se", ]^2, "z"),
    fit(rep(correction(df)^2 * (2 / n + mean(g)^2 / (2 * df)), k), "knha"))
}

conditions <- expand.grid(timepoints_per_phase = c(5, 10, 20), d = c(0, 1.5), tau = c(0, 0.5))
meta <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(j) {
  x <- conditions[j, ]
  runs <- mclapply(1:1000, simulate_meta, k = 6, n = x$timepoints_per_phase, d = x$d, tau = x$tau,
                   mc.cores = cores)
  colMeans(do.call(rbind, runs))
}))
colnames(meta) <- c("estimate_v0.2", "coverage_v0.2", "estimate_v0.3", "coverage_v0.3")
write.csv(cbind(conditions, round(meta, 3)), "simulations/meta_analysis.csv", row.names = FALSE)

# 2. False positive rate of the permutation test under autocorrelation ----------------------------

simulate_p <- function(i, n, autocorrelation) {
  e <- rnorm(2 * n) * c(1, rep(sqrt(1 - autocorrelation^2), 2 * n - 1))
  y <- as.numeric(stats::filter(e, autocorrelation, method = "recursive"))
  statistic <- function(y) abs(sum(y[1:n]) - sum(y) / 2)
  permuted <- replicate(399, statistic(sample(y)))
  (sum(permuted >= statistic(y) - 1e-9) + 1) / 400
}

conditions <- expand.grid(timepoints_per_phase = c(10, 20), autocorrelation = c(0, 0.2, 0.4, 0.6))
conditions$false_positive_rate <- mapply(function(n, r) {
  mean(unlist(mclapply(1:4000, simulate_p, n = n, autocorrelation = r, mc.cores = cores)) <= 0.05)
}, conditions$timepoints_per_phase, conditions$autocorrelation)
write.csv(conditions, "simulations/autocorrelation.csv", row.names = FALSE)

# 3. False positive rate of the meta-analysis under an autocorrelation of 0.4 ----------------------
# six participants with ten timepoints per phase, and no effect

simulate_meta_p <- function(i, k = 6, n = 10, autocorrelation = 0.4) {
  df <- 2 * n - 2
  g <- replicate(k, {
    e <- rnorm(2 * n) * c(1, rep(sqrt(1 - autocorrelation^2), 2 * n - 1))
    y <- as.numeric(stats::filter(e, autocorrelation, method = "recursive"))
    a <- y[1:n]
    b <- y[-(1:n)]
    correction(df) * (mean(b) - mean(a)) / sqrt((var(a) + var(b)) / 2)
  })
  vi <- rep(correction(df)^2 * (2 / n + mean(g)^2 / (2 * df)), k)
  rma(g, vi, test = "knha", control = list(stepadj = 0.5, maxiter = 1000))$pval
}

p <- unlist(mclapply(1:4000, simulate_meta_p, mc.cores = cores))
write.csv(data.frame(autocorrelation = 0.4, false_positive_rate = mean(p <= 0.05)),
          "simulations/autocorrelation_meta_analysis.csv", row.names = FALSE)
