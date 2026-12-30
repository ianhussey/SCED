# How often do the intervals of each participant's standardized change, from sced_multilevel(), contain the true value?
#
# Multiple baseline studies of 20 timepoints, in which everyone starts at a different timepoint and also improves by 0.08
# per timepoint regardless of the intervention. Errors have an SD of 1, so the true standardized change is the true change.
# sced_multilevel(time = "calendar").
#
# Usage: Rscript standardized_participants.R 300    (writes standardized_participants.csv)

library(sced)
invisible(loadNamespace("nlme"))

one_study <- function(cell) {
  k <- cell$participants
  starts <- sample(round(seq(6, 16, length.out = k)))
  change <- if (cell$one_unchanged) c(0, rep(cell$effect, k - 1)) else rnorm(k, cell$effect, 0.5)
  # participants' own error SDs, whose mean square is 1
  spread <- exp(rnorm(k, 0, cell$sd_log_error) - cell$sd_log_error^2)
  data <- do.call(rbind, lapply(seq_len(k), function(i) {
    innovations <- rnorm(20) * c(1, rep(sqrt(1 - cell$autocorrelation^2), 19))
    errors <- as.numeric(filter(innovations, cell$autocorrelation, method = "recursive"))
    in_b <- 1:20 >= starts[i]
    data.frame(Participant = i, Timepoint = 1:20, Condition = ifelse(in_b, "B", "A"),
               Score = rnorm(1) + 0.08 * 1:20 + change[i] * in_b + spread[i] * errors)
  }))
  own <- suppressWarnings(sced_multilevel(data, time = "calendar"))$participants
  data.frame(participant = seq_len(k), spread = spread, true = change, estimate = own$standardized,
             lwr = own$standardized_ci_lwr, upr = own$standardized_ci_upr,
             raw_lwr = own$adjusted_ci_lwr, raw_upr = own$adjusted_ci_upr)
}

cells <- function(set, effect = 1.5, autocorrelation = 0.2, one_unchanged = FALSE, sd_log_error = 0) {
  expand.grid(set = set, participants = c(3, 6, 10), effect = effect, autocorrelation = autocorrelation,
              one_unchanged = one_unchanged, sd_log_error = sd_log_error, stringsAsFactors = FALSE)
}
grid <- rbind(cells("main", autocorrelation = c(0, 0.4)), cells("large effect", effect = 3),
              cells("one unchanged", one_unchanged = TRUE), cells("unequal", sd_log_error = 0.4))

n_studies <- as.integer(commandArgs(TRUE)[1])
RNGkind("L'Ecuyer-CMRG")
set.seed(1)

results <- lapply(seq_len(nrow(grid)), function(g) {
  studies <- parallel::mclapply(seq_len(n_studies), function(i) tryCatch(one_study(grid[g, ]), error = function(e) NULL),
                                mc.cores = parallel::detectCores())
  failed <- mean(vapply(studies, is.null, logical(1)))
  x <- do.call(rbind, studies)
  covered <- x$lwr <= x$true & x$upr >= x$true
  cbind(grid[g, ], failed = failed, missing = mean(is.na(x$lwr)),
        mean_true = mean(x$true), mean_estimate = mean(x$estimate, na.rm = TRUE),
        coverage = mean(covered, na.rm = TRUE), coverage_first = mean(covered[x$participant == 1], na.rm = TRUE),
        coverage_most_variable = mean(covered[x$spread > 1.3], na.rm = TRUE),
        coverage_unstandardized = mean(x$raw_lwr <= x$true & x$raw_upr >= x$true, na.rm = TRUE),
        width = median(x$upr - x$lwr, na.rm = TRUE), row.names = NULL)
})
write.csv(format(do.call(rbind, results), digits = 3), "standardized_participants.csv", row.names = FALSE, quote = FALSE)
