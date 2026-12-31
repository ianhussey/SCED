# Functions that turn data and results into what the app shows. The analyses themselves are all in sced.

# As in shiny, but also works if the app runs in the browser. There, Chrome cancels downloads of links with the attribute
# `download`, because it does not ask the service worker that has the file. Browsers save the file without it too.
downloadButton <- function(...) {
  button <- shiny::downloadButton(...)
  button$attribs$download <- NULL
  button
}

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

# The scores that the main analyses use, i.e., without the follow-up
main_phases <- function(data) data[data$Condition != "FU", ]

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
  table <- data.frame(Participant = participants,
             Phases = unname(phase_order(data)),
             `Scores in A` = as.vector(tapply(data$Condition == "A", data$Participant, sum)[participants]),
             `Scores in B` = as.vector(tapply(in_b, data$Participant, sum)[participants]),
             `B first starts at` = format(as.vector(tapply(data$Timepoint[in_b], data$Participant[in_b], min)[participants]),
                                          drop0trailing = TRUE, trim = TRUE),
             check.names = FALSE)
  if (any(data$Condition == "FU")) {
    table[["Scores at follow-up"]] <- as.vector(tapply(data$Condition == "FU", data$Participant, sum)[participants])
  }
  table
}

# Do participants start phase B at different timepoints?
starts_differ <- function(data) {
  in_b <- data$Condition == "B"
  length(unique(tapply(data$Timepoint[in_b], data$Participant[in_b], min))) > 1
}

# Why the multilevel model cannot be used, or NULL if it can
model_problem <- function(data) {
  data <- main_phases(data)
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
  data <- main_phases(data)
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

# Enough decimals for the size of a standard error
decimals <- function(se) if (is.finite(se) && se > 0) min(max(2, 1 - floor(log10(se))), 6) else 2

# Numbers with enough decimals for the size of their standard error. The minus sign is a plain hyphen, because
# tables lose other signs on computers that do not use UTF-8.
format_change <- function(x, se) {
  sub("^-(0\\.?0*)$", "\\1", formatC(x, digits = decimals(se), format = "f"))
}

# How the results of sced_multilevel() account for time
describe_adjustment <- function(time) {
  switch(time,
         calendar = "adjusted for changes at each timepoint that participants shared",
         linear = "adjusted for a straight trend over time that participants shared",
         none = "not adjusted for changes over time")
}

# The same for sced_followup()
describe_followup_time <- function(time) {
  switch(time,
         none = "not adjusted for changes over time",
         linear = "adjusted for a straight trend over time that is assumed to continue until the follow-up")
}

# What the model assumes about how the change starts
describe_buildup <- function(effect) {
  switch(effect,
         immediate = "The model assumes that scores change at once when phase B starts.",
         gradual = "The model lets the change grow during phase B, and estimates its mean over phase B.")
}

# Whom to leave out because of a baseline trend, as sced_multilevel() calls it
exclude_choices <- c("No, keep everyone, and report who had a trend" = "none",
                     "Yes, and higher scores are an improvement" = "increasing",
                     "Yes, and lower scores are an improvement" = "decreasing")
describe_exclusion <- function(exclude) {
  if (exclude == "none") return("Everyone was kept, whether or not they had a baseline trend.")
  paste0("Participants whose scores were already ", exclude, " in phase A were left out.")
}

exclude_code <- function(exclude) {
  if (exclude != "none") paste0(", exclude_baseline_trend = \"", exclude, "\"")
}

# What the check found. `trends` is from sced_multilevel()
describe_trends <- function(trends, exclude) {
  who <- function(rows) if (any(rows)) paste(trends$Participant[rows], collapse = ", ") else "nobody"
  paste0("Baseline trends: ", if (exclude == "none") {
    paste0("in phase A, scores were already increasing for ", who(trends$trend %in% "increasing"), ", and decreasing for ",
           who(trends$trend %in% "decreasing"), ". Everyone was kept.")
  } else if (any(trends$excluded)) {
    paste0("scores were already ", exclude, " in phase A for ", who(trends$excluded),
           ", who are left out of the results of the model. Report the results with everyone too.")
  } else {
    paste0("nobody's scores were already ", exclude, " in phase A, so nobody was left out.")
  }, if (anyNA(trends$trend)) {
    paste0(" There were too few scores in phase A to check ", who(is.na(trends$trend)), ".")
  })
}
baseline_trend_table <- function(trends) {
  data.frame(Participant = as.character(trends$Participant), `Scores in first phase A` = trends$scores,
             `Nonoverlap of last three scores with earlier ones` = trends$nap, Trend = trends$trend,
             `Left out` = ifelse(trends$excluded, "yes", "no"), check.names = FALSE)
}

# One row for each model that was looked at, and the same as text
viewed_model <- function(result, time, effect, exclude = "none") {
  data.frame(Model = paste0(if (effect == "gradual") "Gradual change, " else "Immediate change, ", describe_adjustment(time),
                            if (exclude != "none") paste0(", without participants with an already ", exclude, " baseline")),
             `Estimated mean change` = result$estimate, `95% CI, lower` = result$ci_lwr, `95% CI, upper` = result$ci_upr,
             p = result$p, `In R` = paste0("sced_multilevel(data, time = \"", time, "\", effect = \"", effect, "\"", exclude_code(exclude), ")"),
             check.names = FALSE)
}
describe_viewed <- function(viewed) {
  se <- min((viewed[["95% CI, upper"]] - viewed[["95% CI, lower"]]) / 4)
  paste0(viewed$Model, ": ", format_change(viewed[["Estimated mean change"]], se), ", 95% CI [",
         format_change(viewed[["95% CI, lower"]], se), ", ", format_change(viewed[["95% CI, upper"]], se), "]")
}

# The model's result in sentences. `effect` and `slope` are from sced_multilevel(), and `slope` is NULL if the change is
# assumed to start at once
describe_effect <- function(effect, time, slope = NULL) {
  if (!all(is.finite(c(effect$estimate, effect$ci_lwr, effect$ci_upr)))) {
    return("The model gave no confidence interval for the mean change, so no result is shown.")
  }
  number <- function(x) format_change(x, effect$se)
  c(paste0("The mean change from A to B was ", number(effect$estimate), " points, 95% CI [", number(effect$ci_lwr), ", ",
           number(effect$ci_upr), "], p ", sced::format_pval_better(effect$p), "."),
    paste0("On average, scores were ", if (effect$estimate < 0) "lower" else "higher", " in B than in A",
           if (effect$ci_lwr <= 0 && effect$ci_upr >= 0) ", but the interval includes no change", ".",
           if (time != "none") paste0(" This is ", describe_adjustment(time), ".")),
    describe_buildup(if (is.null(slope)) "immediate" else "gradual"),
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

# `slope` is from sced_multilevel()
growth_table <- function(slope) {
  data.frame(`Estimated growth` = slope$estimate, `Standard error` = slope$se, df = slope$df,
             `95% CI, lower` = slope$ci_lwr, `95% CI, upper` = slope$ci_upr, check.names = FALSE)
}

# `standardized` is from sced_multilevel(). Only the version that is the counterpart of Cohen's d is shown
standardized_table <- function(standardized) {
  total <- standardized[standardized$denominator == "total", ]
  data.frame(`Design-comparable d` = total$estimate,
             `Design-comparable d 95% CI, lower` = total$ci_lwr, `Design-comparable d 95% CI, upper` = total$ci_upr,
             `Design-comparable d 95% prediction interval, lower` = total$pi_lwr,
             `Design-comparable d 95% prediction interval, upper` = total$pi_upr, check.names = FALSE)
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

# `variation` and `standardized` are from sced_multilevel(), and `intervals`, if there are any, from sced_variation()
variation_table <- function(variation, standardized, intervals = NULL) {
  table <- data.frame(Variation = c("Between participants, in their baseline (SD)", "Between participants, in their change (SD)",
                           "Within participants, between timepoints (SD)", "Between single scores of different people (SD)",
                           "Autocorrelation"),
             Estimate = c(variation$sd_baseline, variation$sd_change, variation$sd_error,
                          standardized$sd[standardized$denominator == "total"], variation$autocorrelation),
             `Used to calculate` = c("", "", "Within-person standardized change", "Design-comparable d", ""),
             check.names = FALSE)
  if (is.null(intervals)) return(table)
  # there is no interval for the SD between single scores
  rows <- match(c("sd_baseline", "sd_change", "sd_error", NA, "autocorrelation"), intervals$parameter)
  data.frame(table[1:2], `95% CI, lower` = intervals$ci_lwr[rows], `95% CI, upper` = intervals$ci_upr[rows], table[3],
             check.names = FALSE)
}

# `phases` is from sced_design()
design_table <- function(phases) {
  data.frame(Participant = as.character(phases$Participant), Phase = phases$Phase, `First timepoint` = phases$first,
             `Last timepoint` = phases$last, Scores = phases$scores, `Timepoints without a score` = phases$without_score,
             check.names = FALSE)
}

# `summary` is from sced_design()
describe_design <- function(summary) {
  paste0(summary$participants, " participant(s) gave ", summary$scores, " scores, and started phase B at ",
         summary$different_starts, " different timepoint(s). The shortest first baseline had ", summary$shortest_baseline,
         " score(s), and the shortest later phase ", summary$shortest_later_phase, ".")
}

# The text from sced_multilevel(), with the results of any other models that were looked at, and the text from
# sced_followup() if there is a follow-up. `current` is the name of the
# model that the text is about, as in `viewed`.
report_text <- function(report, viewed = NULL, current = NULL, followup = NULL) {
  others <- viewed[!viewed$Model %in% current, ]
  if (NROW(others) > 0) {
    report[["results"]] <- paste0(report[["results"]], " Other models of these data gave these mean changes. ",
                                  paste0(describe_viewed(others), ".", collapse = " "))
  }
  if (!is.null(followup)) report[] <- paste(report, followup[names(report)])
  report
}
save_text <- function(report, file) {
  writeLines(enc2utf8(c("Method", "", report[["method"]], "", "Results", "", report[["results"]])), file, useBytes = TRUE)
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
      digits_from <- if (grepl("^(Ruscio|Hedges|Within-person|Design)", column)) 1 else se
      column <- sub(", lower$", "", column)
      x <- ifelse(is.finite(x) & is.finite(upper), paste0("[", number(x, digits_from), ", ", number(upper, digits_from), "]"),
                  "NA")
    } else if (column == "p") {
      x <- sub("^= ", "", sced::format_pval_better(x))
    } else if (column == "df") {
      x <- number(x, 1)
    } else if (is.numeric(x) && column != "Participants") {
      x <- number(x, if (grepl("^(Estimated |Standard error|Difference)", column)) se else 1)
    }
    shown[[column]] <- as.character(x)
  }
  as.data.frame(shown, check.names = FALSE, optional = TRUE)
}

# A table with two header rows. `shown` is from show_table(). `headers` has the columns under each heading, in order, and a
# heading without columns, i.e., NULL, spans both rows.
two_header_table <- function(shown, headers) {
  tags <- htmltools::tags
  single <- vapply(headers, is.null, logical(1))
  stopifnot(sum(pmax(lengths(headers), 1)) == ncol(shown))
  first <- Map(function(heading, columns) {
    if (is.null(columns)) return(tags$th(heading, rowspan = 2, scope = "col"))
    tags$th(heading, colspan = length(columns), scope = "colgroup", class = "heading")
  }, names(headers), headers)
  second <- lapply(unlist(headers[!single], use.names = FALSE), tags$th, scope = "col")
  rows <- lapply(seq_len(nrow(shown)), function(i) tags$tr(lapply(unname(as.list(shown[i, ])), tags$td)))
  tags$div(class = "table-responsive two-headers", tags$table(
    class = paste("table", if (nrow(shown) > 1) "table-striped"),
    tags$thead(tags$tr(unname(first)), tags$tr(second)), tags$tbody(rows)))
}

# What someone needs to know to report or repeat the results
about_table <- function(source, time = NULL, effect = "immediate", unadjusted = FALSE, exclude = "none") {
  about <- c("Data" = source,
             "Results of the model" = if (!is.null(time)) {
               paste0("Multilevel model, ", describe_adjustment(time), ". ", describe_buildup(effect), " ",
                      describe_exclusion(exclude), " In R: sced_multilevel(data, time = \"", time, "\", effect = \"", effect, "\"", exclude_code(exclude), ")")
             } else {
               "Not included, because the model was not used"
             },
             "Within-person standardized change" = if (!is.null(time)) {
               paste("The change divided by the standard deviation of one person's scores. Not comparable with Cohen's d or",
                     "with the design-comparable d")
             },
             "Design-comparable d" = if (!is.null(time)) {
               paste("The mean change divided by the standard deviation between single scores of different people. Akin to",
                     "Cohen's d in a group study. See Pustejovsky, Hedges, and Shadish (2014),",
                     "https://doi.org/10.3102/1076998614547577")
             },
             "Effect sizes" = if (unadjusted) {
               "Each participant's data alone, not adjusted for changes over time. In R: sced_analysis(data)"
             },
             "Direction" = "Positive changes mean that scores were higher in B than in A",
             "Limits" = "These results do not by themselves show that the intervention caused the change",
             "sced version" = as.character(utils::packageVersion("sced")))
  data.frame(Item = names(about), Description = unname(about))
}

# Save tables as .csv files in one .zip file. The files are named after the tables, e.g., "each_person.csv".
save_zip <- function(tables, file) {
  folder <- tempfile("tables")
  dir.create(folder)
  on.exit(unlink(folder, recursive = TRUE))
  for (name in names(tables)) save_csv(tables[[name]], file.path(folder, paste0(csv_name(name), ".csv")))
  zip::zip(file, list.files(folder), root = folder)
}
csv_name <- function(name) gsub(" ", "_", tolower(name))
save_csv <- function(table, file) utils::write.csv(table, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")

# A Quarto document with the code for the same results. `settings` has the choices made in the app:
#   file, sheet    what to read, or `file = NULL` for the example data
#   time, effect   how the model accounts for time, and how the change starts, or NULL if the model cannot be used
#   exclude        whom to leave out because of a baseline trend, or NULL for nobody
#   viewed         the models that were looked at, from viewed_model()
#   level, spread, stepped, x_label, y_label, height     for sced_plot(), with the height in pixels
#   improvement, important, labels, scores, baseline     for sced_plot_brinley(), with NULL for what was not set
#   variation_ci   whether to include the results of sced_variation()
#   followup       `time` for sced_followup(), or NULL if there is no follow-up
#   unadjusted     whether to include the results of sced_analysis()
#   digits         decimals of the tables
qmd_code <- function(settings) {
  # code of a call, without the arguments that are NULL
  call_text <- function(name, ...) {
    arguments <- list(...)
    arguments <- arguments[!vapply(arguments, is.null, logical(1))]
    values <- vapply(arguments, function(x) if (inherits(x, "name")) as.character(x) else deparse(x), character(1))
    named <- if (is.null(names(values))) "" else ifelse(names(values) == "", "", paste0(names(values), " = "))
    paste0(name, "(", paste0(named, values, collapse = ", "), ")")
  }
  chunk <- function(..., options = character()) {
    c("```{r}", if (length(options) > 0) paste("#|", options), ..., "```", "")
  }
  only_if <- function(value, set = value) if (isTRUE(value)) set
  data <- as.name("data")
  model <- if (!is.null(settings$time)) as.name("model")
  digits <- settings$digits

  level <- if (settings$level != "model") settings$level else if (is.null(model)) "mean"
  plot <- call_text("sced_plot", data, model = if (is.null(level)) model, level = level,
                    show_MAD_interval = only_if(settings$level == "median" && settings$spread),
                    stepped_phase_change = only_if(settings$stepped))
  brinley <- call_text("sced_plot_brinley", data, compare = only_if(settings$baseline, "baseline"),
                       model = if (!settings$baseline) model, pooled = if (is.null(model)) "none",
                       improvement = settings$improvement, important_change = settings$important,
                       show_data = only_if(settings$scores), label = if (!settings$labels) FALSE)

  c("---", "title: \"Results from the sced app\"", "format:", "  html:", "    embed-resources: true", "---", "",
    paste0("Made with version ", utils::packageVersion("sced"), " of the sced package. To install it, use ",
           "`remotes::install_github(\"ianhussey/sced\")`."), "",
    if (!is.null(settings$file)) c("Save this document in the same folder as your data file, and then render it.", ""),
    "# Data", "",
    chunk("library(sced)", "",
          paste("data <-", if (is.null(settings$file)) "simulated_data" else {
            call_text("sced_read", settings$file, sheet = settings$sheet)
          })),
    if (!is.null(model)) {
      c("# Model", "", paste0("One multilevel model, ", describe_adjustment(settings$time), ". ", describe_buildup(settings$effect)), "",
        chunk(paste("model <-", call_text("sced_multilevel", data, time = settings$time, effect = settings$effect,
                                              exclude_baseline_trend = settings$exclude)),
              "cat(model$code)"),
        if (NROW(settings$viewed) > 1) {
          c(paste("These models of the data were looked at in the app. Report all of them, and say which one was planned.",
                  "The rest of this document is about the model above."), "",
            paste0("- ", describe_viewed(settings$viewed), ". `", settings$viewed[["In R"]], "`"), "")
        })
    },
    "# Each person", "",
    chunk(paste(plot, "+"), paste0("  ", call_text("ggplot2::labs", x = settings$x_label, y = settings$y_label)),
          options = c("fig-width: 7", paste("fig-height:", round(settings$height / 96, 1)))),
    if (!is.null(model)) {
      c("The change, and the within-person standardized change (`standardized`):", "",
        chunk("columns <- c(\"Participant\", \"adjusted\", \"adjusted_ci_lwr\", \"adjusted_ci_upr\",",
              "             \"standardized\", \"standardized_ci_lwr\", \"standardized_ci_upr\")",
              paste0("knitr::kable(round_df(model$participants[columns], ", digits, "))")))
    },
    if (settings$unadjusted) {
      c("Effect sizes that are not adjusted for time:", "",
        chunk("effect_sizes <- sced_analysis(data)",
              "columns <- c(\"Participant\", \"median_difference\", \"ruscios_A\", \"ruscios_A_ci_lwr\", \"ruscios_A_ci_upr\",",
              "             \"hedges_g\", \"hedges_g_ci_lwr\", \"hedges_g_ci_upr\")",
              paste0("knitr::kable(round_df(effect_sizes[columns], ", digits, "))")))
    },
    "# Everyone together", "",
    paste("A modified Brinley plot ([Blampied, 2017](https://doi.org/10.1016/j.beth.2016.09.002);",
          "[Manolov & Tanious, 2022](https://doi.org/10.1177/0145445520982969)). Each point is a participant, and points",
          "on the diagonal did not change."), "",
    chunk(brinley, options = c("fig-width: 6", "fig-height: 6.3")),
    if (!is.null(model)) {
      c("The mean change, with its 95% confidence interval (`ci`) and prediction interval (`pi`):", "",
        chunk("effect <- model$effect", "effect$p <- sub(\"^= \", \"\", format_pval_better(effect$p))",
              paste0("knitr::kable(round_df(effect, ", digits, "))")),
        paste("Design-comparable d, which is akin to Cohen's d in a group study",
              "([Pustejovsky, Hedges, and Shadish, 2014](https://doi.org/10.3102/1076998614547577)):"), "",
        chunk("d <- model$standardized[model$standardized$denominator == \"total\", ]",
              paste0("knitr::kable(round_df(d, ", digits, "), row.names = FALSE)")),
        if (settings$effect == "gradual") {
          c("How much the change grew per timepoint in phase B:", "",
            chunk(paste0("knitr::kable(round_df(model$slope, ", max(3, digits), "))")))
        },
        "How much participants varied:", "",
        chunk(paste0("knitr::kable(round_df(model$variation, ", digits, "))")),
        if (isTRUE(settings$variation_ci)) {
          c("With 95% confidence intervals:", "",
            chunk(paste0("knitr::kable(round_df(sced_variation(model), ", digits, "))")))
        },
        if (!is.null(settings$followup)) {
          c("# Follow-up", "", paste0("The mean change from phase A to follow-up, ", describe_followup_time(settings$followup), "."), "",
            chunk(paste("followup <-", call_text("sced_followup", data, time = settings$followup,
                                                  exclude_baseline_trend = settings$exclude)),
                  "followup$effect$p <- sub(\"^= \", \"\", format_pval_better(followup$effect$p))",
                  paste0("knitr::kable(round_df(followup$effect, ", digits, "))")))
        },
        "These results do not by themselves show that the intervention caused the change.", "",
        "# Check of the model", "",
        "`?sced_plot_residuals` explains how to read this plot.", "",
        chunk("sced_plot_residuals(model)", options = c("fig-width: 6", "fig-height: 7.5")),
        "# Text for an article", "",
        "Edit this before you use it. Replace \"points\" with the units of your scores, and complete the part in brackets.", "",
        chunk("cat(model$report, sep = \"\\n\\n\")", if (!is.null(settings$followup)) {
          "cat(\"\", followup$report, sep = \"\\n\\n\")"
        }, options = "results: asis"))
    },
    "# Design", "",
    chunk("design <- sced_design(data)", "knitr::kable(design$phases)"),
    chunk("knitr::kable(design$summary)"),
    "# Software", "",
    chunk("sessionInfo()"))
}

# Where the data goes, or NULL if someone put the app on a server, because then it does leave the user's computer.
# `in_browser` is whether R itself runs in the browser (webR), as on the website.
privacy_text <- function(in_browser, hostname) {
  if (in_browser) {
    paste("Your data stays on your computer. When you use this app at ianhussey.github.io/sced/app, it runs entirely in",
          "your browser, so your data is never uploaded or sent anywhere.")
  } else if (isTRUE(hostname %in% c("127.0.0.1", "localhost"))) {
    "Your data stays on your computer. The app runs in R on this computer, so your data is never uploaded or sent anywhere."
  }
}
