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
    "The multilevel model needs at least three participants, so its results are not shown."
  } else if (any(data$Timepoint != round(data$Timepoint))) {
    "The multilevel model needs timepoints that are whole numbers, such as 1, 2, 3, so its results are not shown."
  } else if (anyDuplicated(data[c("Participant", "Timepoint")]) > 0) {
    "The multilevel model needs each participant's timepoints to be different, so its results are not shown."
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

# Numbers with enough decimals for the size of their standard error. The minus sign is a plain hyphen, because
# tables lose other signs on computers that do not use UTF-8.
format_change <- function(x, se) {
  digits <- if (is.finite(se) && se > 0) min(max(2, 1 - floor(log10(se))), 6) else 2
  sub("^-(0\\.?0*)$", "\\1", formatC(x, digits = digits, format = "f"))
}

# How the results of sced_multilevel() account for time
describe_adjustment <- function(time) {
  switch(time,
         calendar = "adjusted for changes at each timepoint that participants shared",
         linear = "adjusted for a straight trend over time that participants shared",
         none = "not adjusted for changes over time")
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
           if (time != "none") paste0(" This is ", describe_adjustment(time), ".")),
    if (all(is.finite(c(effect$pi_lwr, effect$pi_upr)))) {
      paste0("The change of a new, similar participant would be expected to be between ", number(effect$pi_lwr), " and ",
             number(effect$pi_upr), " points (95% prediction interval). This is a rough guide if there are few participants.")
    })
}

# Tables ---------------------------------------------------------------------------------------------------------------
# Each result has one table with numbers, for the download, which show_table() turns into text for the screen. All
# changes and effect sizes are positive if scores were higher in B.

# `effect` is from sced_multilevel()
mean_change_table <- function(effect) {
  data.frame(Participants = effect$k, `Estimated mean change` = effect$estimate, `Standard error` = effect$se,
             df = effect$df, p = effect$p,
             `95% CI, lower` = effect$ci_lwr, `95% CI, upper` = effect$ci_upr,
             `95% prediction interval, lower` = effect$pi_lwr, `95% prediction interval, upper` = effect$pi_upr,
             check.names = FALSE)
}

# `standardized` is from sced_multilevel(). Only the version that is the counterpart of Cohen's d is shown
standardized_table <- function(standardized) {
  total <- standardized[standardized$denominator == "total", ]
  data.frame(`Design-comparable d` = total$estimate, `95% CI, lower` = total$ci_lwr, `95% CI, upper` = total$ci_upr,
             `Standard deviation used` = total$sd, check.names = FALSE)
}

# `participants` is from sced_multilevel()
person_change_table <- function(participants) {
  data.frame(Participant = participants$Participant, `Estimated change` = participants$adjusted,
             `95% CI, lower` = participants$adjusted_ci_lwr, `95% CI, upper` = participants$adjusted_ci_upr,
             `Within-person standardized change` = participants$standardized,
             `Within-person standardized change 95% CI, lower` = participants$standardized_ci_lwr,
             `Within-person standardized change 95% CI, upper` = participants$standardized_ci_upr, check.names = FALSE)
}

# `results` is from sced_analysis()
effect_size_table <- function(results) {
  data.frame(Participant = as.character(results$Participant), `Difference in medians` = results$median_difference,
             `Ruscio's A` = results$ruscios_A,
             `Ruscio's A 95% CI, lower` = results$ruscios_A_ci_lwr, `Ruscio's A 95% CI, upper` = results$ruscios_A_ci_upr,
             `Hedges' g` = results$hedges_g,
             `Hedges' g 95% CI, lower` = results$hedges_g_ci_lwr, `Hedges' g 95% CI, upper` = results$hedges_g_ci_upr,
             check.names = FALSE)
}

# `variation` is from sced_multilevel()
variation_table <- function(variation) {
  data.frame(Variation = c("Between participants, in their baseline (SD)", "Between participants, in their change (SD)",
                           "Within participants, between timepoints (SD)", "Autocorrelation"),
             Estimate = unlist(variation[c("sd_baseline", "sd_change", "sd_error", "autocorrelation")], use.names = FALSE))
}

# Numbers as text, with each pair of lower and upper limits in one column. Changes have as many decimals as `se` calls
# for, and other numbers have two.
show_table <- function(table, se = 1) {
  number <- function(x, se) {
    ifelse(is.finite(x), vapply(x, function(value) format_change(value, se), character(1)), "NA")
  }
  shown <- list()
  for (column in names(table)) {
    x <- table[[column]]
    if (grepl(", upper$", column)) next
    if (grepl(", lower$", column)) {
      upper <- table[[sub("lower$", "upper", column)]]
      digits_from <- if (grepl("^(Ruscio|Hedges|Within-person)", column)) 1 else se
      column <- sub(", lower$", "", column)
      x <- ifelse(is.finite(x) & is.finite(upper), paste0("[", number(x, digits_from), ", ", number(upper, digits_from), "]"),
                  "NA")
    } else if (column == "p") {
      x <- sub("^= ", "", sced::format_pval_better(x))
    } else if (column == "df") {
      x <- number(x, 1)
    } else if (is.numeric(x) && column != "Participants") {
      x <- number(x, if (grepl("^(Estimated |Standard error|Standard deviation|Difference)", column)) se else 1)
    }
    shown[[column]] <- as.character(x)
  }
  as.data.frame(shown, check.names = FALSE, optional = TRUE)
}

# What someone needs to know to report or repeat the results
about_table <- function(source, time = NULL, unadjusted = FALSE) {
  about <- c("Data" = source,
             "Results of the model" = if (!is.null(time)) {
               paste0("Multilevel model, ", describe_adjustment(time), ". In R: sced_multilevel(data, time = \"", time, "\")")
             } else {
               "Not included, because the model was not used"
             },
             "Within-person standardized change" = if (!is.null(time)) {
               paste("The change divided by the standard deviation of one person's scores. Not comparable with Cohen's d or",
                     "with the design-comparable d")
             },
             "Design-comparable d" = if (!is.null(time)) {
               paste("The mean change divided by the standard deviation between single scores of different people. Akin to",
                     "Cohen's d in a group study")
             },
             "Effect sizes" = if (unadjusted) {
               "Each participant's data alone, not adjusted for changes over time. In R: sced_analysis(data)"
             },
             "Direction" = "Positive changes mean that scores were higher in B than in A",
             "Limits" = "These results do not by themselves show that the intervention caused the change",
             "sced version" = as.character(utils::packageVersion("sced")))
  data.frame(Item = names(about), Description = unname(about))
}
