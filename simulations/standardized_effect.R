# Which standard deviation should the change estimated by sced_multilevel() be divided by, and how good are the
# intervals of the result?
#
# Multiple baseline studies of 20 or 40 timepoints, in which everyone starts at a different timepoint and also improves
# by 0.08 per timepoint regardless of the intervention. Errors have an SD of 1. sced_multilevel(time = "calendar").
#
# Usage: Rscript standardized_effect.R 1000    (writes standardized_effect.csv)

library(sced)
invisible(loadNamespace("nlme"))
internal <- asNamespace("sced")

simulate_study <- function(cell) {
  k <- cell$participants
  n <- cell$timepoints
  starts <- sample(round(seq(0.3 * n, 0.8 * n, length.out = k)))
  # the levels and changes, which are correlated in one condition
  level <- rnorm(k)
  change <- cell$cor_level_change * level + sqrt(1 - cell$cor_level_change^2) * rnorm(k)
  # participants' own error SDs, whose mean square is 1
  spread <- exp(rnorm(k, 0, cell$sd_log_error) - cell$sd_log_error^2)
  do.call(rbind, lapply(seq_len(k), function(i) {
    innovations <- rnorm(n) * c(1, rep(sqrt(1 - cell$autocorrelation^2), n - 1))
    errors <- as.numeric(filter(innovations, cell$autocorrelation, method = "recursive"))
    in_b <- seq_len(n) >= starts[i]
    data.frame(Participant = i, Timepoint = seq_len(n), Condition = ifelse(in_b, "B", "A"),
               Score = cell$sd_baseline * level[i] + 0.08 * seq_len(n) +
                 (cell$effect + cell$sd_change * change[i]) * in_b + spread[i] * errors)
  }))
}

# The two intervals that the lmeInfo and scdhlm packages offer: symmetric around the estimate (their default), and from a
# noncentral t distribution. Written here from the formulas of Pustejovsky, Hedges, & Shadish (2014).
symmetric_t <- function(estimate, se, variance, df) {
  if (df <= 2) return(c(NA, NA))
  j <- 1 - 3 / (4 * df - 1)
  d <- estimate / sqrt(variance)
  se_d <- j * sqrt(se^2 / variance * df / (df - 2) + d^2 * (df / (df - 2) - 1 / j^2))
  j * d + c(-1, 1) * qt(0.975, df) * se_d
}
noncentral_t <- function(estimate, se, variance, df) {
  kappa <- se / sqrt(variance)
  t <- estimate / se
  limit <- function(p) {
    f <- function(ncp) suppressWarnings(pt(t, df, ncp)) - p
    tryCatch(uniroot(f, c(max(t - 12, -37), min(t + 12, 37)))$root * kappa, error = function(e) NA_real_)
  }
  c(limit(0.975), limit(0.025))
}

one_study <- function(cell) {
  data <- simulate_study(cell)
  fit <- suppressWarnings(sced_multilevel(data, time = "calendar"))
  small_sample <- internal$kenward_roger(fit$model_fit, "ConditionB")
  effect <- fit$effect
  v <- fit$variation
  estimated <- c(v$sd_baseline, v$sd_change, v$sd_error)^2
  true <- c(cell$sd_baseline, cell$sd_change, 1)^2

  # weights of the variances of the level, the change, and the errors in each denominator
  denominators <- list(within = c(0, 0, 1), total = c(1, 0, 1), total_both_phases = c(1, 0.5, 1),
                       between = c(1, 0, 0), change = c(0, 1, 0))
  rows <- lapply(names(denominators), function(name) {
    weights <- denominators[[name]]
    variance <- sum(weights * estimated)
    vcov <- small_sample$variance_vcov[1:3, 1:3]
    variance_se <- sqrt(max(as.numeric(t(weights) %*% vcov %*% weights), 0))
    d <- internal$standardize_effect(effect$estimate, c(effect$ci_lwr, effect$ci_upr), variance, variance_se)
    nct <- noncentral_t(effect$estimate, effect$se, variance, d$sd_df)
    sym <- symmetric_t(effect$estimate, effect$se, variance, d$sd_df)
    data.frame(denominator = name, true = cell$effect / sqrt(sum(weights * true)), estimate = d$estimate,
               uncorrected = effect$estimate / d$sd, lwr = d$ci_lwr, upr = d$ci_upr, nct_lwr = nct[1], nct_upr = nct[2],
               sym_lwr = sym[1], sym_upr = sym[2],
               df = d$sd_df)
  })

  # SDs calculated from the scores, without a model
  phases <- split(data$Score, list(data$Participant, data$Condition))
  a <- data$Score[data$Condition == "A"]
  raw <- c(raw_within = sqrt(sum(sapply(phases, function(x) sum((x - mean(x))^2))) / sum(lengths(phases) - 1)),
           raw_baseline = sd(a), raw_all = sd(data$Score))
  raw_true <- cell$effect / c(1, rep(sqrt(cell$sd_baseline^2 + 1), 2))
  rows$raw <- data.frame(denominator = names(raw), true = raw_true, estimate = effect$estimate / raw,
                         uncorrected = effect$estimate / raw, lwr = NA, upr = NA, nct_lwr = NA, nct_upr = NA,
                         sym_lwr = NA, sym_upr = NA, df = NA)
  out <- do.call(rbind, rows)
  out$raw_covered <- effect$ci_lwr <= cell$effect & effect$ci_upr >= cell$effect
  out$significant <- effect$p < 0.05
  out
}

cells <- function(participants = c(4, 6, 10), timepoints = 20, effect = 1.5, sd_baseline = 1, sd_change = 0.5,
                  autocorrelation = 0.2, cor_level_change = 0, sd_log_error = 0, set = "main") {
  expand.grid(set = set, participants = participants, timepoints = timepoints, effect = effect,
              sd_baseline = sd_baseline, sd_change = sd_change, autocorrelation = autocorrelation,
              cor_level_change = cor_level_change, sd_log_error = sd_log_error, stringsAsFactors = FALSE)
}
grid <- rbind(cells(sd_baseline = c(0.5, 1, 2), autocorrelation = c(0, 0.4)),
              cells(sd_change = c(0, 1), set = "change"),
              cells(effect = c(0, 3), set = "effect"),
              cells(timepoints = 40, set = "longer"),
              cells(cor_level_change = -0.6, set = "correlated"),
              cells(sd_log_error = 0.4, set = "unequal"))

n_studies <- as.integer(commandArgs(TRUE)[1])
RNGkind("L'Ecuyer-CMRG")
set.seed(1)

results <- lapply(seq_len(nrow(grid)), function(g) {
  studies <- parallel::mclapply(seq_len(n_studies), function(i) tryCatch(one_study(grid[g, ]), error = function(e) NULL),
                                mc.cores = parallel::detectCores())
  failed <- mean(vapply(studies, is.null, logical(1)))
  studies <- do.call(rbind, studies)
  summarise <- function(x) {
    covered <- function(lwr, upr) mean(lwr <= x$true & upr >= x$true, na.rm = TRUE)
    data.frame(denominator = x$denominator[1], true = x$true[1],
               mean = mean(x$estimate), median = median(x$estimate, na.rm = TRUE), sd = sd(x$estimate),
               mean_uncorrected = mean(x$uncorrected),
               coverage = covered(x$lwr, x$upr), coverage_nct = covered(x$nct_lwr, x$nct_upr),
               coverage_symmetric = covered(x$sym_lwr, x$sym_upr),
               missing_nct = mean(is.na(x$nct_lwr) | is.na(x$nct_upr)),
               width = median(x$upr - x$lwr, na.rm = TRUE), width_nct = median(x$nct_upr - x$nct_lwr, na.rm = TRUE),
               disagrees_nct = mean((x$nct_lwr > 0 | x$nct_upr < 0) != x$significant, na.rm = TRUE),
               median_df = median(x$df), coverage_unstandardized = mean(x$raw_covered), failed = failed)
  }
  cbind(grid[g, ], do.call(rbind, lapply(split(studies, studies$denominator), summarise)), row.names = NULL)
})
write.csv(format(do.call(rbind, results), digits = 3), "standardized_effect.csv", row.names = FALSE, quote = FALSE)
