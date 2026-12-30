# How often do 95% intervals for each participant's change contain their true change?
# Compares the participants' `adjusted` change in sced_multilevel() with a Welch interval of the difference in means, and
# with an interval around the estimate that is pulled towards the mean (`multilevel`), which the package does not provide.
#
# There are 20 timepoints, starts spread from 6 to 16, errors with an SD of 1, and baselines with an SD of 1. In the
# conditions called "nonresponder", one participant's true change is 0 and everyone else's is 1.2. Otherwise, true
# changes have a mean of 1 and an SD of `sd_change`. Except with time = "none", scores rise by 0.08 per timepoint.
# Conditions share random numbers, so differences between them are more precise than each result is.
#
# Usage: Rscript person_intervals.R 250    (about 5 minutes on 4 cores; writes person_intervals.csv)

library(sced)
invisible(lapply(c("nlme", "dplyr", "tidyr"), loadNamespace))

# Estimates of targets that can include a random effect, for a model with covariance parameters theta (variances, and the
# autocorrelation last). `targets` is a list with, for each participant, l (fixed effects) and b (0/1:
# is the participant's random change part of the target?).
target_intervals <- function(y, X, data, theta, targets, variances) {
  id <- as.integer(factor(data$Participant))
  in_b <- as.numeric(data$Condition == "B")
  same <- outer(id, id, "==")
  lag <- abs(outer(data$Timepoint, data$Timepoint, "-"))
  both_b <- same * outer(in_b, in_b)
  L <- sapply(targets, function(t) t$l)
  own_b <- sapply(seq_along(targets), function(i) targets[[i]]$b * (id == i) * in_b)
  has_b <- sapply(targets, function(t) t$b)
  parts <- function(theta) {          # theta = level variance, change variance, error variance, autocorrelation
    V <- theta[1] * same + theta[2] * both_b + theta[3] * same * theta[4]^lag
    Vi <- chol2inv(chol(V))
    ViX <- Vi %*% X
    phi <- solve(crossprod(X, ViX))
    C <- theta[2] * own_b                                 # covariance of scores and random changes
    weights <- Vi %*% C + ViX %*% phi %*% (L - crossprod(ViX, C))
    list(V = V, Vi = Vi, ViX = ViX, phi = phi, weights = weights,
         mse = colSums(weights * (V %*% weights)) - 2 * colSums(weights * C) + theta[2] * has_b)
  }
  now <- parts(theta)

  free <- variances                                       # which elements of theta were estimated
  step <- c(1e-4, 1e-4, 1e-4, 1e-4) * c(rep(theta[3], 3), 1)
  moved <- lapply(free, function(j) {
    up <- down <- theta
    up[j] <- up[j] + step[j]
    if (!(j <= 2 && theta[j] < step[j])) down[j] <- down[j] - step[j]   # one-sided at zero
    u <- parts(up); d <- parts(down); h <- up[j] - down[j]
    list(weights = (u$weights - d$weights) / h, mse = (u$mse - d$mse) / h)
  })

  # expected REML information of the covariance parameters
  P <- now$Vi - now$ViX %*% now$phi %*% t(now$ViX)
  slope <- ifelse(lag >= 1, lag * theta[4]^pmax(lag - 1, 0), 0)
  dV <- list(same * 1, both_b, same * theta[4]^lag, theta[3] * same * slope)[free]
  PdV <- lapply(dV, function(d) P %*% d)
  information <- sapply(PdV, function(a) sapply(PdV, function(b) sum(a * t(b)) / 2))
  W <- solve(information, tol = 0)

  k <- length(targets)
  extra <- df <- numeric(k)
  for (i in seq_len(k)) {
    gradient <- sapply(moved, function(m) m$mse[i])
    D <- sapply(moved, function(m) m$weights[, i])
    extra[i] <- sum(W * crossprod(D, now$V %*% D))
    df[i] <- 2 * now$mse[i]^2 / as.numeric(t(gradient) %*% W %*% gradient)
  }
  data.frame(estimate = colSums(now$weights * y), mse = now$mse, extra = extra, df = df)
}

# Partly pooled: mean change + the participant's random change, from a model of sced_multilevel()
partly_pooled <- function(fit) {
  data <- fit$data
  X <- model.matrix(formula(fit), data)
  theta <- c(diag(as.matrix(nlme::getVarCov(fit))), fit$sigma^2,
             coef(fit$modelStruct$corStruct, unconstrained = FALSE)[[1]])
  l <- as.numeric(colnames(X) == "ConditionB")
  target_intervals(data$Score, X, data, theta, rep(list(list(l = l, b = 1)), nlevels(data$Participant)), 1:4)
}

simulate_study <- function(k, sd_change, rho, trend, nonresponder) {
  start <- sample(round(seq(6, 16, length.out = k)))
  change <- if (nonresponder) c(0, rep(1.2, k - 1)) else rnorm(k, 1, sd_change)
  data <- do.call(rbind, lapply(seq_len(k), function(i) {
    e <- rnorm(20); for (t in 2:20) e[t] <- rho * e[t - 1] + sqrt(1 - rho^2) * e[t]
    b <- 1:20 >= start[i]
    data.frame(Participant = i, Timepoint = 1:20, Condition = ifelse(b, "B", "A"),
               Score = rnorm(1) + trend * (1:20) + change[i] * b + e)
  }))
  list(data = data, change = change)
}

one_run <- function(c) {
  s <- simulate_study(c$k, c$sd_change, c$rho, if (c$time == "none") 0 else 0.08, c$nonresponder)
  k <- c$k
  out <- function(method, estimate, half) data.frame(method, i = 1:k, estimate, half, true = s$change)
  fit <- tryCatch(suppressWarnings(sced_multilevel(s$data, time = c$time)), error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  p <- tryCatch(partly_pooled(fit$model_fit), error = function(e) NULL)
  if (is.null(p)) return(NULL)
  w <- split(s$data, s$data$Participant)
  r <- rbind(
    out("welch", fit$participants$difference,
        sapply(w, \(x) diff(t.test(x$Score[x$Condition == "B"], x$Score[x$Condition == "A"])$conf.int) / 2)),
    out("pooled", p$estimate, qt(.975, k - 1) * sqrt(p$mse)),
    # with the uncertainty of the covariance parameters, in the style of Kenward and Roger
    out("pooled_corrected", p$estimate, qt(.975, pmax(p$df, 1)) * sqrt(p$mse + 2 * p$extra)),
    out("adjusted", fit$participants$adjusted,
        (fit$participants$adjusted_ci_upr - fit$participants$adjusted_ci_lwr) / 2))
  cbind(r, sd_hat = fit$variation$sd_change)
}

# the calendar model in full, and the other two with 6 participants
cells <- function(k, sd_change, time, nonresponder = FALSE)
  expand.grid(k = k, sd_change = sd_change, rho = c(0, .4), time = time, nonresponder = nonresponder,
              stringsAsFactors = FALSE)
grid <- rbind(cells(c(4, 6, 10), c(0, .4, .8), "calendar"), cells(3, .4, "calendar"),
              cells(6, c(0, .4, .8), c("none", "linear")), cells(c(4, 6, 10), NA, "calendar", TRUE))
RNGkind("L'Ecuyer-CMRG"); set.seed(1)
n <- as.integer(commandArgs(TRUE)[1])
results <- do.call(rbind, lapply(seq_len(nrow(grid)), function(g) {
  runs <- parallel::mclapply(seq_len(n), function(r) { x <- one_run(grid[g, ]); if (!is.null(x)) x$run <- r; x },
                             mc.cores = parallel::detectCores())
  failed <- mean(vapply(runs, function(x) !is.data.frame(x), NA))
  cbind(grid[g, ], failed, do.call(rbind, runs[vapply(runs, is.data.frame, NA)]), row.names = NULL)
}))
results$covered <- abs(results$estimate - results$true) <= results$half
results$near_zero <- results$sd_hat < 0.05
summarise <- function(x) data.frame(
  coverage = mean(x$covered), median_halfwidth = median(x$half), p90_halfwidth = quantile(x$half, .9),
  rmse = sqrt(mean((x$estimate - x$true)^2)), excludes_zero = mean(abs(x$estimate) > x$half),
  near_zero = mean(x$near_zero), coverage_near_zero = mean(x$covered[x$near_zero]),
  coverage_nonresponder = if (x$nonresponder[1]) mean(x$covered[x$i == 1]) else NA,
  nonresponder_flagged = if (x$nonresponder[1]) mean((abs(x$estimate) > x$half)[x$i == 1]) else NA,
  failed = x$failed[1], missing = mean(is.na(x$covered)))
key <- factor(paste(results$k, results$sd_change, results$rho, results$time, results$nonresponder, results$method))
table <- do.call(rbind, lapply(split(results, key), function(x)
  cbind(x[1, c("k", "sd_change", "rho", "time", "nonresponder", "method")], round(summarise(x), 3))))
write.csv(table, "person_intervals.csv", row.names = FALSE)

# the same when participants differ in how variable their scores are, which the models assume they do not:
# 6 participants, time = "calendar", SD of true changes 0.4, and errors with an SD of 0.5, 1, or 1.5
RNGkind("L'Ecuyer-CMRG"); set.seed(2)
runs <- parallel::mclapply(seq_len(800), function(r) {
  start <- sample(seq(6, 16, 2)); sds <- c(.5, .5, 1, 1, 1.5, 1.5); change <- rnorm(6, 1, .4)
  rho <- if (r %% 2) 0 else 0.4
  data <- do.call(rbind, lapply(1:6, function(i) {
    e <- rnorm(20); for (t in 2:20) e[t] <- rho * e[t - 1] + sqrt(1 - rho^2) * e[t]
    b <- 1:20 >= start[i]
    data.frame(Participant = i, Timepoint = 1:20, Condition = ifelse(b, "B", "A"),
               Score = rnorm(1) + .08 * (1:20) + change[i] * b + sds[i] * e)
  }))
  fit <- tryCatch(suppressWarnings(sced_multilevel(data, time = "calendar")), error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  p <- partly_pooled(fit$model_fit)
  a <- fit$participants
  data.frame(sd = sds, rho, mean_ok = fit$effect$ci_lwr <= 1 & fit$effect$ci_upr >= 1,
             pooled = abs(p$estimate - change) <= qt(.975, 5) * sqrt(p$mse),
             adjusted = a$adjusted_ci_lwr <= change & a$adjusted_ci_upr >= change)
}, mc.cores = parallel::detectCores())
r <- do.call(rbind, runs[vapply(runs, is.data.frame, NA)])
print(round(aggregate(cbind(mean_ok, pooled, adjusted) ~ sd + rho, r, mean), 3)); cat(nrow(r) / 6, "runs\n")
