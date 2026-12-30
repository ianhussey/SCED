# Functions that turn data and results into what the app shows. The analyses themselves are all in sced.

# Evaluate `code`, and return its value along with the text of any messages, warnings, and error
collect <- function(code) {
  notes <- character()
  add <- function(condition) notes <<- c(notes, trimws(conditionMessage(condition)))
  error <- NULL
  value <- withCallingHandlers(
    tryCatch(code, error = function(e) {
      error <<- conditionMessage(e)
      NULL
    }),
    message = function(m) {
      add(m)
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      add(w)
      invokeRestart("muffleWarning")
    })
  list(value = value, notes = unique(notes), error = error)
}

# The sheets of an Excel file, or NULL for other files
file_sheets <- function(file) {
  if (!tolower(tools::file_ext(file)) %in% c("xlsx", "xls")) return(NULL)
  tryCatch(readxl::excel_sheets(file), error = function(e) NULL)
}

# Each participant's order of phases, as text, e.g., "A, B"
phase_order <- function(data) {
  data <- data[order(data$Timepoint), ]
  vapply(split(as.character(data$Condition), data$Participant), function(x) paste(rle(x)$values, collapse = ", "),
         character(1))
}

# One row per participant, to check that the file was read as intended
describe_data <- function(data) {
  in_b <- data$Condition == "B"
  participants <- names(phase_order(data))
  data.frame(Participant = participants,
             Phases = unname(phase_order(data)),
             `Scores in A` = as.vector(tapply(!in_b, data$Participant, sum)[participants]),
             `Scores in B` = as.vector(tapply(in_b, data$Participant, sum)[participants]),
             `B first starts at` = format(as.vector(tapply(data$Timepoint[in_b], data$Participant[in_b], min)[participants]),
                                          drop0trailing = TRUE, trim = TRUE),
             check.names = FALSE)
}

# Do participants start phase B at different timepoints?
starts_differ <- function(data) {
  in_b <- data$Condition == "B"
  length(unique(tapply(data$Timepoint[in_b], data$Participant[in_b], min))) > 1
}

# Why the multilevel model cannot be used, or NULL if it can
model_problem <- function(data) {
  if (length(unique(data$Participant)) < 3) {
    "The multilevel model needs at least three participants, so no mean change is shown."
  } else if (any(data$Timepoint != round(data$Timepoint))) {
    "The multilevel model needs timepoints that are whole numbers, such as 1, 2, 3, so no mean change is shown."
  } else if (anyDuplicated(data[c("Participant", "Timepoint")]) > 0) {
    "The multilevel model needs each participant's timepoints to be different, so no mean change is shown."
  }
}

# The question about time, and its possible answers. Comparing participants at the same timepoint is only possible if
# some of them are in phase A while others are in phase B.
time_question <- function(data) {
  phases <- tapply(as.character(data$Condition), data$Timepoint, function(x) length(unique(x)))
  if (any(phases == 2)) {
    list(label = "Was everyone measured over the same period?",
         choices = c("Yes, e.g., timepoint 5 was the same week for everyone" = "calendar",
                     "No, participants took part at different times" = "linear",
                     "Do not adjust for changes over time" = "none"),
         help = NULL)
  } else {
    list(label = "How should changes over time be handled?",
         choices = c("Assume that any change over time is a straight line" = "linear",
                     "Do not adjust for changes over time" = "none"),
         help = paste("There is no timepoint at which some participants were in phase A while others were in phase B.",
                      if (all(phase_order(data) == "A, B")) {
                        paste("No analysis can then separate the intervention from other changes over time, unless you",
                              "assume what those changes look like. These data cannot check that assumption.")
                      } else {
                        "An event that affected everyone cannot be separated from the intervention."
                      }))
  }
}

# Numbers with enough decimals for the size of their standard error, and a true minus sign
format_change <- function(x, se) {
  digits <- if (is.finite(se) && se > 0) min(max(2, 1 - floor(log10(se))), 6) else 2
  sub("^-", "\u2212", sub("^-(0\\.?0*)$", "\\1", formatC(x, digits = digits, format = "f")))
}

# The model's result in sentences. `effect` is from sced_multilevel()
describe_effect <- function(effect, time) {
  if (!all(is.finite(c(effect$estimate, effect$ci_lwr, effect$ci_upr)))) {
    return("The model gave no confidence interval for the mean change, so no result is shown.")
  }
  number <- function(x) format_change(x, effect$se)
  c(paste0("The mean change from A to B was ", number(effect$estimate), " points, 95% CI [", number(effect$ci_lwr), ", ",
           number(effect$ci_upr), "], p ", sced::format_pval_better(effect$p), "."),
    paste0("On average, scores were ", if (effect$estimate < 0) "lower" else "higher", " in B than in A",
           if (effect$ci_lwr <= 0 && effect$ci_upr >= 0) ", but the interval includes no change", ".",
           switch(time,
                  calendar = " This is adjusted for changes at each timepoint that participants shared.",
                  linear = " This is adjusted for a straight trend over time that participants shared.",
                  none = "")),
    if (all(is.finite(c(effect$pi_lwr, effect$pi_upr)))) {
      paste0("The change of a new, similar participant would be expected to be between ", number(effect$pi_lwr), " and ",
             number(effect$pi_upr), " points (95% prediction interval). This is a rough guide if there are few participants.")
    })
}

# The model's estimates of variation, with names that can be read
describe_variation <- function(variation) {
  data.frame(Variation = c("Between participants, in their baseline (SD)", "Between participants, in their change (SD)",
                           "Within participants, between timepoints (SD)", "Autocorrelation"),
             Estimate = vapply(unlist(variation[c("sd_baseline", "sd_change", "sd_error", "autocorrelation")]),
                               function(x) format_change(x, 0.1), character(1)))
}
