# Comparison of 95% intervals for one participant's Ruscio's A and Hedges' g, for the "Intervals for effect sizes" article.
# Run from the package's root folder. Needs the bootES and SingleCaseES packages, which are only used to check that the
# fast versions below give the same results as the packages do.
# Takes about 10 minutes on four cores (uses forking, so set cores to 1 on Windows).

library(parallel)

cores <- 4
runs <- 2000
boots <- 2000
RNGkind("L'Ecuyer-CMRG")
set.seed(42)
z <- qnorm(.975)

# Data ----------------------------------------------------------------------------------------------------------------

ar1 <- function(n, rho) { e <- rnorm(n); if (rho > 0) for (t in 2:n) e[t] <- rho * e[t - 1] + sqrt(1 - rho^2) * e[t]; e }
rate <- function(x) pmin(pmax(round(x), 0), 10)
# each returns the scores of both phases. d is the difference in means, in units of the smaller SD, before any rounding
generators <- list(
  normal     = function(nA, nB, d) list(rnorm(nA), rnorm(nB, d)),
  normal_ar2 = function(nA, nB, d) { e <- ar1(nA + nB, .2); list(e[1:nA], d + e[-(1:nA)]) },
  normal_ar4 = function(nA, nB, d) { e <- ar1(nA + nB, .4); list(e[1:nA], d + e[-(1:nA)]) },
  unequal_sd = function(nA, nB, d) list(rnorm(nA), rnorm(nB, d, 2)),
  skewed     = function(nA, nB, d) list((rgamma(nA, 2) - 2) / sqrt(2), d + (rgamma(nB, 2) - 2) / sqrt(2)),
  rating     = function(nA, nB, d) list(rate(rnorm(nA, 3, 1.5)), rate(rnorm(nB, 3 + 1.5 * d, 1.5))),
  counts     = function(nA, nB, d) list(rpois(nA, 3), rpois(nB, 3 + sqrt(3) * d)),
  unequal_sd_A = function(nA, nB, d) list(rnorm(nA, 0, 2), rnorm(nB, d)))

# Ruscio's A ----------------------------------------------------------------------------------------------------------

A_hat <- function(a, b) { o <- outer(b, a, "-"); mean((o > 0) + .5 * (o == 0)) }

# as in ruscios_A_boot(), but resampling the matrix of pairwise comparisons
A_bca <- function(a, b, ia, ib) {
  o <- outer(b, a, "-"); s <- (o > 0) + .5 * (o == 0); A <- mean(s); nA <- length(a); nB <- length(b)
  wa <- weights_of(ia, nA); wb <- weights_of(ib, nB)
  t <- sort(rowSums((wb %*% s) * wa))
  jack <- c((nB * A - rowMeans(s)) / (nB - 1), (nA * A - colMeans(s)) / (nA - 1))
  bca_limits(t, A, jack)
}
weights_of <- function(i, n) matrix(tabulate(i + (row(i) - 1) * n, nrow(i) * n), nrow(i), byrow = TRUE) / n
bca_limits <- function(t, est, jack) {
  z0 <- qnorm(mean(t < est - 1e-10)); u <- mean(jack) - jack; acc <- sum(u^3) / (6 * sum(u^2)^1.5)
  q <- z0 + c(-z, z); p <- pnorm(z0 + q / (1 - acc * q)); p <- ifelse(is.na(p), c(.025, .975), p)
  t[pmin(pmax(round(p * length(t)), 1), length(t))]
}
# Newcombe's (2006) method 5: the values of A that the estimate does not differ from, using the variance at that value
A_newcombe <- function(A, nA, nB) {
  h <- (nA + nB) / 2 - 1
  excess <- function(x) (A - x)^2 - z^2 * x * (1 - x) * (1 + h * (1 - x) / (2 - x) + h * x / (1 + x)) / (nA * nB)
  e <- 1e-9
  c(if (A < e) 0 else uniroot(excess, c(0, min(A, 1 - e)), tol = 1e-9)$root,
    if (A > 1 - e) 1 else uniroot(excess, c(max(A, e), 1), tol = 1e-9)$root)
}
# SingleCaseES 0.7.4 uses the same method, but its interval has no width when the estimate is 0 or 1
A_singlecasees <- function(A, nA, nB) if (A %in% 0:1) c(A, A) else A_newcombe(A, nA, nB)
# Wald interval on the logit scale with DeLong's variance
A_logit <- function(a, b) {
  o <- outer(b, a, "-"); s <- (o > 0) + .5 * (o == 0); A <- mean(s)
  se <- sqrt(var(rowMeans(s)) / length(b) + var(colMeans(s)) / length(a))
  if (A %in% 0:1) c(NA, NA) else plogis(qlogis(A) + c(-z, z) * se / (A * (1 - A)))
}

# Hedges' g -----------------------------------------------------------------------------------------------------------

J <- function(df) exp(lgamma(df / 2) - log(sqrt(df / 2)) - lgamma((df - 1) / 2))
g_hat <- function(a, b) { df <- length(a) + length(b) - 2
  J(df) * (mean(b) - mean(a)) / sqrt((sum((a - mean(a))^2) + sum((b - mean(b))^2)) / df) }

g_boot <- function(a, b, ia, ib) {
  nA <- length(a); nB <- length(b); df <- nA + nB - 2
  xa <- matrix(a[ia], nrow(ia)); xb <- matrix(b[ib], nrow(ib)); ma <- rowMeans(xa); mb <- rowMeans(xb)
  t <- J(df) * (mb - ma) / sqrt((rowSums((xa - ma)^2) + rowSums((xb - mb)^2)) / df); t <- sort(t[is.finite(t)])
  if (length(t) < .95 * nrow(ia)) return(list(bca = c(NA, NA), percentile = c(NA, NA)))
  list(bca = {
    # stratified influence values, as in boot.ci()
    la <- (nA - 1) * (g_hat(a, b) - vapply(1:nA, function(i) g_hat(a[-i], b), 0))
    lb <- (nB - 1) * (g_hat(a, b) - vapply(1:nB, function(i) g_hat(a, b[-i]), 0))
    l <- c((la - mean(la)) / nA, (lb - mean(lb)) / nB)
    if (all(is.finite(l))) bca_limits(t, g_hat(a, b), -l) else c(NA, NA)
  }, percentile = unname(quantile(t, c(.025, .975))))
}
# estimate +/- 1.96 standard errors, as in SingleCaseES::SMD(std_dev = "pooled")
g_formula <- function(g, nA, nB) { df <- nA + nB - 2; g + c(-z, z) * J(df) * sqrt(1 / nA + 1 / nB + g^2 / (2 * df)) }
# exact for normal scores with equal variances: values of delta that the observed t does not differ from
g_noncentral <- function(g, nA, nB) {
  df <- nA + nB - 2; m <- sqrt(1 / nA + 1 / nB); t <- g / J(df) / m
  f <- function(p) { h <- function(ncp) suppressWarnings(pt(t, df, ncp)) - p
    tryCatch(uniroot(h, t + c(-1, 1) * (4 + abs(t)), extendInt = "downX", tol = 1e-6)$root * m, error = function(e) NA) }
  if (abs(t) > 35) c(NA, NA) else c(f(.975), f(.025))
}

# Check against the packages ------------------------------------------------------------------------------------------

if (requireNamespace("SingleCaseES", quietly = TRUE)) {
  for (i in 1:20) {
    x <- generators$normal(6, 9, 1)
    nap <- SingleCaseES::NAP(A_data = x[[1]], B_data = x[[2]])
    smd <- SingleCaseES::SMD(A_data = x[[1]], B_data = x[[2]], std_dev = "pool")
    stopifnot(max(abs(c(nap$CI_lower, nap$CI_upper) - A_singlecasees(nap$Est, 6, 9))) < 1e-3,
              max(abs(c(smd$CI_lower, smd$CI_upper) - g_formula(g_hat(x[[1]], x[[2]]), 6, 9))) < .02)
  }
}

# Simulation ----------------------------------------------------------------------------------------------------------

one_run <- function(i, f, nA, nB, d) {
  x <- f(nA, nB, d); a <- x[[1]]; b <- x[[2]]
  ia <- matrix(sample.int(nA, nA * boots, TRUE), boots); ib <- matrix(sample.int(nB, nB * boots, TRUE), boots)
  A <- A_hat(a, b); g <- g_hat(a, b); no_g <- !is.finite(g); none <- c(NA, NA)
  gb <- if (no_g) list(none, none) else g_boot(a, b, ia, ib)
  rbind(c(A, A_bca(a, b, ia, ib)), c(A, A_singlecasees(A, nA, nB)), c(A, A_newcombe(A, nA, nB)), c(A, A_logit(a, b)),
        c(g, gb[[1]]), c(g, gb[[2]]), c(g, if (no_g) none else g_formula(g, nA, nB)), c(g, if (no_g) none else g_noncentral(g, nA, nB)))
}
effect <- rep(c("Ruscio's A", "Hedges' g"), each = 4)
method <- c("BCa bootstrap", "SingleCaseES", "Newcombe", "Logit Wald", "BCa bootstrap", "Percentile bootstrap", "Formula", "Noncentral t")

if (!exists("check_only")) {
  conditions <- expand.grid(d = c(0, 1.5, 3), phase = c("3/3", "5/5", "10/10", "20/20", "5/15"), data = names(generators),
                            stringsAsFactors = FALSE)
  results <- do.call(rbind, lapply(seq_len(nrow(conditions)), function(j) {
    s <- conditions[j, ]; n <- as.numeric(strsplit(s$phase, "/")[[1]]); f <- generators[[s$data]]
    # true values, from the marginal distributions
    marginal <- if (grepl("normal", s$data)) generators$normal else f
    big <- marginal(1e6, 1e6, s$d); r <- rank(c(big[[1]], big[[2]]))
    true_A <- (mean(r[-(1:1e6)]) - (1e6 + 1) / 2) / 1e6
    true_g <- (mean(big[[2]]) - mean(big[[1]])) / sqrt(((n[1] - 1) * var(big[[1]]) + (n[2] - 1) * var(big[[2]])) / (sum(n) - 2))
    sims <- simplify2array(mclapply(seq_len(runs), one_run, f = f, nA = n[1], nB = n[2], d = s$d, mc.cores = cores))
    truth <- ifelse(effect == "Hedges' g", true_g, true_A); e <- 1e-6
    est <- sims[, 1, ]; lo <- sims[, 2, ]; hi <- sims[, 3, ]; est[!is.finite(est)] <- NA
    data.frame(data = s$data, d = s$d, n_A = n[1], n_B = n[2], effect_size = effect, method = method, truth = truth,
               mean_estimate = rowMeans(est, na.rm = TRUE),
               coverage = rowMeans(lo <= truth + e & hi >= truth - e, na.rm = TRUE),
               truth_above = rowMeans(hi < truth - e, na.rm = TRUE), truth_below = rowMeans(lo > truth + e, na.rm = TRUE),
               median_width = apply(hi - lo, 1, median, na.rm = TRUE),
               no_width = rowMeans(hi - lo < e, na.rm = TRUE), no_interval = rowMeans(is.na(lo) | is.na(hi)))
  }))
  results[] <- lapply(results, function(x) if (is.numeric(x)) round(x, 4) else x)
  write.csv(results, "simulations/effect_size_intervals.csv", row.names = FALSE)
}
