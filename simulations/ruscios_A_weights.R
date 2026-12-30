# Weighting of participants when pooling Ruscio's A, for the "Pooling Ruscio's A" article.
# Run from the package's root folder. Takes about 7 minutes on four cores (uses forking, so set cores to 1 on Windows).

library(metafor)
library(parallel)

cores <- 4
runs <- 1000
RNGkind("L'Ecuyer-CMRG")
set.seed(42)

phase_lengths <- list(
  "5 each"                  = function(k) cbind(rep(5, k), 5),
  "3-10 and 3-30"           = function(k) cbind(sample(3:10, k, TRUE), sample(3:30, k, TRUE)),
  "half 5, half 40"         = function(k) { n <- rep(c(5, 40), length.out = k); cbind(n, n) },
  "one 100, the rest 8"     = function(k) { n <- c(100, rep(8, k - 1)); cbind(n, n) })

estimate_A <- function(a, b) {
  (sum(rank(c(b, a))[seq_along(b)]) / length(b) - (length(b) + 1) / 2) / length(a)
}

# approximate sampling variance of A (Newcombe, 2006)
A_variance <- function(A, n_a, n_b) {
  m <- (n_a + n_b) / 2 - 1
  A * (1 - A) * (1 + m * (1 - A) / (2 - A) + m * A / (1 + A)) / (n_a * n_b)
}

# weighted mean, with a t interval on the logit scale. `v` is proportional to each participant's assumed variance
pool <- function(A, v) {
  w <- (1 / v) / sum(1 / v)
  est <- sum(w * A)
  a <- w^2 / (1 - w)
  se <- sqrt(sum(a * (A - est)^2)) / (est * (1 - est))
  S <- diag(v) - 1 / sum(1 / v)
  df <- sum(a * diag(S))^2 / sum(outer(a, a) * S^2)
  if (!is.finite(se) || se == 0) return(c(est, NA, NA))
  c(est, plogis(qlogis(est) + c(-1, 1) * qt(.975, df) * se))
}

simulate_pooling <- function(i, k, d, tau, lengths, informative) {
  n <- phase_lengths[[lengths]](k)
  delta <- rnorm(k, d, tau)
  # shorter phases have the larger effects
  if (informative) delta <- sort(delta, decreasing = TRUE)[order(order(n[, 1], runif(k)))]
  A <- vapply(seq_len(k), function(j) estimate_A(rnorm(n[j, 1]), rnorm(n[j, 2], delta[j])), numeric(1))
  v <- A_variance(mean(A), n[, 1], n[, 2])
  tau2 <- if (sd(A) == 0) 0 else suppressWarnings(rma(A, v, control = list(stepadj = 0.5, maxiter = 1000)))$tau2
  c(pool(A, rep(1, k)), pool(A, 1 / rowSums(n)), if (sd(A) == 0) c(mean(A), NA, NA) else pool(A, v + tau2))
}

conditions <- rbind(
  expand.grid(k = c(4, 6, 15), d = c(0, 1.5, 2.5), tau = c(0, 0.5, 1), lengths = names(phase_lengths),
              informative = FALSE, stringsAsFactors = FALSE),
  expand.grid(k = c(4, 6, 15), d = c(0, 1.5, 2.5), tau = c(0.5, 1), lengths = "half 5, half 40",
              informative = TRUE, stringsAsFactors = FALSE))

results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(j) {
  x <- conditions[j, ]
  true_A <- pnorm(x$d / sqrt(2 + x$tau^2))
  sims <- do.call(rbind, mclapply(seq_len(runs), simulate_pooling, k = x$k, d = x$d, tau = x$tau, lengths = x$lengths,
                                  informative = x$informative, mc.cores = cores))
  do.call(rbind, lapply(1:3, function(m) {
    s <- sims[, 3 * (m - 1) + 1:3]
    data.frame(x, true_A = true_A, weights = c("equal", "data points", "random effects")[m],
               bias = mean(s[, 1]) - true_A, rmse = sqrt(mean((s[, 1] - true_A)^2)),
               coverage = mean(s[, 2] <= true_A & s[, 3] >= true_A, na.rm = TRUE),
               width = mean(s[, 3] - s[, 2], na.rm = TRUE), no_interval = mean(is.na(s[, 2])))
  }))
}))
results[] <- lapply(results, function(x) if (is.numeric(x)) round(x, 4) else x)
write.csv(results, "simulations/ruscios_A_weights.csv", row.names = FALSE)
