skip_if_not_installed("shiny", "1.7.4")
skip_if_not_installed("bslib", "0.6.0")
skip_if_not_installed("zip")

app <- system.file("apps", "sced", package = "sced")
helpers <- new.env()
sys.source(file.path(app, "R", "helpers.R"), helpers)

staggered <- function(...) {
  withr::with_seed(1, simulate_data(participants = 3, timepoints_a = c(5, 7, 9), timepoints_b = c(10, 8, 6), ...))
}
same_start <- function(...) {
  withr::with_seed(1, simulate_data(participants = 3, timepoints_a = 6, timepoints_b = 6, ...))
}
upload <- function(data) {
  file <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  utils::write.csv(data, file, row.names = FALSE)
  data.frame(name = "data.csv", datapath = file)
}

test_that("the app ships with the package", {
  expect_identical(list_apps(), "sced")
  expect_true(file.exists(file.path(app, "app.R")))
  expect_s3_class(shiny::shinyAppDir(app), "shiny.appobj")
})

test_that("run_app() opens the app, and rejects unknown apps", {
  opened <- NULL
  local_mocked_bindings(runApp = function(appDir, ...) opened <<- list(appDir, ...), .package = "shiny")
  run_app(port = 1234)
  expect_equal(opened, list(app, display.mode = "normal", port = 1234))
  expect_error(run_app("nope"), "should be")
})

test_that("sced_app() still opens the app, with a warning", {
  opened <- NULL
  local_mocked_bindings(runApp = function(appDir, ...) opened <<- appDir, .package = "shiny")
  expect_warning(sced_app(), "run_app", class = "deprecatedWarning")
  expect_equal(opened, app)
})

test_that("messages, warnings, and errors are collected", {
  result <- helpers$collect({
    message("one")
    warning("two")
    3
  })
  expect_equal(result, list(value = 3, notes = c("one", "two"), error = NULL))
  expect_equal(helpers$collect(stop("no"))$error, "no")
})

test_that("data are described", {
  data <- staggered(design = "ABAB")
  described <- helpers$describe_data(data)
  expect_equal(described$Phases, rep("A, B, A, B", 3))
  expect_equal(described[["Scores in A"]], c(10, 14, 18))
  expect_equal(described[["B first starts at"]], c("6", "8", "10"))
})

test_that("answers about time are offered only if sced_multilevel() accepts them", {
  for (data in list(staggered(), same_start(), staggered(design = "ABAB"), same_start(design = "ABAB"))) {
    choices <- helpers$time_question(data)$choices
    expect_equal("calendar" %in% choices, is.null(helpers$collect(sced_multilevel(data, "calendar"))$error))
  }
  expect_match(helpers$time_question(same_start())$help, "cannot check")
  expect_no_match(helpers$time_question(same_start(design = "ABAB"))$help, "cannot check")
})

test_that("the reasons not to use the model are those of sced_multilevel()", {
  data <- as.data.frame(staggered())
  two <- data[data$Participant != data$Participant[1], ]
  halves <- transform(data, Timepoint = Timepoint / 2)
  repeated <- rbind(data, data[1, ])
  expect_null(helpers$model_problem(data))
  for (problem in list(two, halves, repeated)) {
    expect_type(helpers$model_problem(problem), "character")
    expect_error(suppressWarnings(sced_multilevel(problem, time = "none")))
  }
})

test_that("the result is described in words", {
  effect <- data.frame(k = 6, estimate = -1.234, se = 0.3, df = 5, p = 0.012, ci_lwr = -2, ci_upr = -0.4, pi_lwr = -3,
                       pi_upr = 0.5)
  text <- helpers$describe_effect(effect, "linear")
  expect_match(text[1], "was -1.23 points, 95% CI [-2.00, -0.40]", fixed = TRUE)
  expect_match(text[2], "lower in B than in A. This is adjusted for a straight trend", fixed = TRUE)
  effect$ci_upr <- 0.1
  expect_match(helpers$describe_effect(effect, "none")[2], "includes no change")
  effect$ci_upr <- NaN
  expect_match(helpers$describe_effect(effect, "none"), "no result")

  expect_equal(helpers$format_change(0.001234, 0.0005), "0.00123")
  expect_equal(helpers$format_change(-0.001, 0.5), "0.00")
})

test_that("the app fits the chosen model, and plots it", {
  shiny::testServer(app, {
    expect_error(data(), "Load your data")

    session$setInputs(file = upload(staggered()), level = "model", spread = FALSE, stepped = TRUE, x_label = "Week", y_label = "Mood",
                      improvement = "unset", important = NA, labels = TRUE, scores = FALSE, baseline = FALSE)
    expect_equal(nrow(data()), 45)
    expect_equal(sced_plot_now()$labels$y, "Mood")
    expect_null(sced_plot_now()$labels$caption)
    expect_match(output$model_note$html, "answer the questions")
    expect_error(brinley())

    session$setInputs(effect = "immediate", time = "calendar")
    expected <- sced_multilevel(data(), time = "calendar")
    expect_equal(model()$value$effect, expected$effect)
    expect_match(output$result$html, helpers$format_change(expected$effect$estimate, expected$effect$se), fixed = TRUE)
    expect_s3_class(brinley()$value, "ggplot")
    expect_no_match(output$result$html, "Not adjusted for time")
    expect_match(sced_plot_now()$labels$caption, "multilevel model, adjusted for")
    session$setInputs(level = "median", spread = TRUE)
    expect_match(sced_plot_now()$labels$caption, "medians, not adjusted")

    session$setInputs(time = "none", improvement = "lower", important = 1)
    expect_match(output$model_note$html, "Not adjusted for time")
    expect_s3_class(brinley()$value, "ggplot")

    session$setInputs(important = -1)
    expect_error(brinley(), "above zero")
    session$setInputs(important = NA, baseline = TRUE)
    expect_equal(brinley()$value$labels$x, "First half of phase A, mean")
  })
})

test_that("the app explains data that do not fit", {
  shiny::testServer(app, {
    session$setInputs(level = "model", spread = FALSE, stepped = FALSE, x_label = "", y_label = "", improvement = "unset", important = NA,
                      labels = TRUE, scores = FALSE, baseline = FALSE)

    wrong <- transform(as.data.frame(staggered()), Score = "x")
    session$setInputs(file = upload(wrong))
    expect_match(output$data_status$html, "Score must be a number")
    expect_error(data(), "could not be loaded")

    data <- as.data.frame(staggered())
    session$setInputs(file = upload(data[data$Participant != data$Participant[1], ]))
    expect_match(output$model_note$html, "at least three participants")
    expect_match(sced_plot_now()$labels$caption, "phase means, not adjusted")
    expect_s3_class(brinley()$value, "ggplot")

    # an answer that the new data does not allow is not used
    session$setInputs(effect = "immediate", time = "calendar", file = upload(same_start()))
    expect_error(model())
  })
})

test_that("tables have the results of the package's functions", {
  data <- staggered()
  model <- sced_multilevel(data, time = "linear")
  table <- helpers$person_change_table(model$participants)
  expect_equal(table[["Estimated change"]], model$participants$adjusted)
  expect_equal(table[["95% CI, upper"]], model$participants$adjusted_ci_upr)

  expect_equal(table[["Within-person standardized change"]], model$participants$standardized)

  results <- sced_analysis(data)
  shown <- helpers$show_table(helpers$effect_size_table(results))
  expect_named(shown, c("Participant", "Difference in medians", "Ruscio's A", "Ruscio's A 95% CI", "Hedges' g",
                        "Hedges' g 95% CI"))
  expect_equal(shown[["Ruscio's A"]], helpers$format_change(results$ruscios_A, 1))

  shown <- helpers$show_table(data.frame(Participant = c("a", "b"), `Estimated change` = c(-1.234, NA), `95% CI, lower` = c(-2, NA),
                                         `95% CI, upper` = c(-0.5, NA), check.names = FALSE), se = 0.3)
  expect_equal(shown[["Estimated change"]], c("-1.23", "NA"))
  # some computers lose other characters in tables, and with them the sign
  expect_true(all(utf8ToInt(paste(unlist(shown), collapse = "")) < 128))
  expect_equal(shown[["95% CI"]], c("[-2.00, -0.50]", "NA"))
})

test_that("tables can be downloaded, and unadjusted effect sizes are left out unless asked for", {
  shiny::testServer(app, {
    session$setInputs(file = upload(staggered()), unadjusted = FALSE)
    expect_false(has_results())

    session$setInputs(effect = "immediate", time = "calendar")
    expect_true(has_results())
    files <- zip::zip_list(output$save_tables)$filename
    expect_setequal(files, c("each_person.csv", "mean_change.csv", "variation.csv", "baseline_trend.csv", "design.csv", "about.csv"))
    saved <- read.csv(output$save_mean_change, check.names = FALSE)
    expect_equal(saved[["Estimated mean change"]], model()$value$effect$estimate)
    expect_equal(saved[["Design-comparable d"]], model()$value$standardized$estimate[1])
    expect_equal(read.csv(output$save_each_person, check.names = FALSE)[["Estimated change"]],
                 model()$value$participants$adjusted)
    expect_equal(read.csv(output$save_variation)$Estimate[4], model()$value$standardized$sd[1])
    expect_match(output$person_change$html, "colspan=\"2\"")
    expect_match(output$result$html, "10.3102/1076998614547577", fixed = TRUE)
    expect_error(output$effect_sizes)

    session$setInputs(unadjusted = TRUE)
    expect_match(output$effect_sizes$html, "not adjusted for time")
    expect_true("effect_sizes.csv" %in% zip::zip_list(output$save_tables)$filename)
    expect_equal(effect_sizes()$value$hedges_g, sced_analysis(data())$hedges_g)
  })
  expect_match(helpers$about_table("x", "calendar")$Description[2], "adjusted for changes at each timepoint")
  expect_false("Effect sizes" %in% helpers$about_table("x")$Item)
})

test_that("the sheet called Data is read, unless another is chosen", {
  shiny::testServer(app, {
    file <- system.file("extdata", "sced_template.xlsx", package = "sced")
    session$setInputs(file = data.frame(name = "data.xlsx", datapath = file))
    expect_match(output$data_status$html, "no data in it yet")
    session$setInputs(sheet = "Example")
    expect_equal(nrow(data()), 16)
    session$setInputs(example = 1)
    expect_equal(nrow(data()), nrow(simulated_data))
  })
})

# run the code of a Quarto document, from the folder of the data file, and return what it made
run_qmd <- function(qmd, folder = tempdir()) {
  lines <- readLines(qmd)
  inside <- cumsum(grepl("^```", lines)) %% 2 == 1 & !grepl("^```", lines)
  results <- new.env(parent = globalenv())
  old <- setwd(folder)
  on.exit(setwd(old))
  results$drawn <- list()
  for (code in parse(text = lines[inside])) {
    utils::capture.output(value <- eval(code, results))
    if (inherits(value, "ggplot")) results$drawn <- c(results$drawn, list(value))
  }
  results
}

test_that("the downloaded R code reproduces the results", {
  skip_on_cran() # slow
  skip_if_not_installed("knitr")
  shiny::testServer(app, {
    session$setInputs(level = "model", spread = FALSE, stepped = TRUE, x_label = "Week", y_label = "A \"quoted\" label",
                      improvement = "higher", important = 0.5, labels = FALSE, scores = TRUE, baseline = FALSE,
                      unadjusted = TRUE, file = upload(staggered()), time = "linear", effect = "gradual")
    file.copy(input$file$datapath, file.path(tempdir(), input$file$name), overwrite = TRUE)
    results <- run_qmd(output$save_qmd)
    expect_equal(results$model$effect, model()$value$effect)
    expect_equal(results$effect_sizes, effect_sizes()$value)
    expect_equal(results$drawn[[1]]$labels, sced_plot_now()$labels)
    expect_equal(results$drawn[[2]]$labels, brinley()$value$labels)
    expect_equal(results$drawn[[2]]$data, brinley()$value$data)

    session$setInputs(example = 1, effect = "immediate", time = "calendar", baseline = TRUE, level = "median", spread = TRUE)
    results <- run_qmd(output$save_qmd)
    expect_equal(results$model$effect, model()$value$effect)
    expect_equal(results$drawn[[2]]$labels, brinley()$value$labels)

    # without the model
    two <- subset(as.data.frame(staggered()), Participant %in% unique(Participant)[1:2])
    session$setInputs(file = upload(two), baseline = FALSE, level = "model")
    file.copy(input$file$datapath, file.path(tempdir(), input$file$name), overwrite = TRUE)
    results <- suppressWarnings(run_qmd(output$save_qmd))
    expect_null(results$model)
    expect_equal(results$drawn[[1]]$labels, sced_plot_now()$labels)
  })
})

test_that("the app only says that data stays on the computer if it does", {
  expect_match(helpers$privacy_text(TRUE, "ianhussey.github.io"), "runs entirely in your browser")
  expect_match(helpers$privacy_text(FALSE, "127.0.0.1"), "runs in R on this computer")
  expect_null(helpers$privacy_text(FALSE, "example.shinyapps.io"))
})

test_that("the change can be immediate or gradual, and looking at both is reported", {
  skip_on_cran() # slow
  shiny::testServer(app, {
    session$setInputs(level = "model", spread = FALSE, stepped = FALSE, x_label = "", y_label = "", improvement = "unset",
                      important = NA, labels = TRUE, scores = FALSE, baseline = FALSE, screen = "data",
                      file = upload(staggered()), time = "linear")
    # both questions have to be answered
    expect_false(has_results())
    expect_match(output$model_note$html, "answer the questions")

    # an answer that is changed before the results are shown does not count
    session$setInputs(effect = "gradual")
    session$setInputs(effect = "immediate")
    expect_null(viewed())
    session$setInputs(screen = "results")
    expect_equal(nrow(viewed()), 1)
    expect_null(tables()$Growth)

    session$setInputs(effect = "gradual")
    gradual <- sced_multilevel(data(), time = "linear", effect = "gradual")
    expect_equal(model()$value$effect, gradual$effect)
    expect_equal(tables()$Growth[["Estimated growth"]], gradual$slope$estimate)
    expect_match(sced_plot_now()$labels$caption, "grow during phase B")
    expect_match(brinley()$value$labels$caption, "grow during phase B")
    expect_match(output$model_note$html, "2 models of these data")
    expect_equal(tables()[["Models viewed"]][["Estimated mean change"]][2], gradual$effect$estimate)
    expect_true(any(grepl("Report all of them", readLines(output$save_qmd))))
    session$setInputs(effect = "immediate")
    expect_equal(nrow(viewed()), 2)

    session$setInputs(example = 1)
    expect_null(tables()[["Models viewed"]])
  })
})

test_that("the app helps to write up the study", {
  skip_on_cran() # slow
  shiny::testServer(app, {
    session$setInputs(level = "model", spread = FALSE, stepped = FALSE, x_label = "", y_label = "", improvement = "unset",
                      important = NA, labels = TRUE, scores = FALSE, baseline = FALSE, unadjusted = FALSE, screen = "results",
                      file = upload(staggered()), time = "linear")
    # the design does not depend on the model, but the rest does
    expect_match(output$design$html, "45 scores")
    expect_false(has_report())

    session$setInputs(effect = "immediate")
    expect_true(has_report())
    expect_match(output$report$html, "Say whether you chose this model")
    expect_no_match(output$report$html, "Other models")
    expect_s3_class(residual_plot(), "ggplot")
    expect_no_match(output$variation, "95% CI", fixed = TRUE)

    # the other models that were looked at are part of the text, but not the current one
    session$setInputs(effect = "gradual")
    expect_match(report()[["results"]], "mean changes. Immediate change, adjusted", fixed = TRUE)
    expect_no_match(report()[["results"]], "Gradual change, adjusted")
    expect_true(report()[["method"]] %in% readLines(output$save_report))

    session$setInputs(variation_ci = TRUE)
    expected <- sced_variation(model()$value)
    expect_equal(tables()$Variation[["95% CI, upper"]], expected$ci_upr[c(1:3, NA, 4)])
    expect_match(output$variation, "95% CI", fixed = TRUE)
    expect_true(any(grepl("sced_variation(model)", readLines(output$save_qmd), fixed = TRUE)))
    expect_equal(read.csv(output$save_design)$Scores, sced_design(data())$phases$scores)
  })
})

test_that("the app shows a follow-up", {
  skip_on_cran() # slow
  study <- staggered()
  followup <- data.frame(Participant = rep(unique(study$Participant), each = 2), Timepoint = max(study$Timepoint) + 5:6,
                         Score = c(3, 4, 4, 6, 5, 5), Condition = "FU")
  study <- rbind(study[names(followup)], followup)
  shiny::testServer(app, {
    session$setInputs(level = "model", spread = FALSE, stepped = FALSE, x_label = "", y_label = "", improvement = "unset",
                      important = NA, labels = TRUE, scores = FALSE, baseline = FALSE, unadjusted = FALSE, screen = "results",
                      file = upload(study), time = "linear", effect = "immediate")
    expect_match(output$data_summary, "Scores at follow-up")
    expected <- sced_followup(data())
    expect_equal(tables()[["Follow-up"]][["Estimated mean change"]], expected$effect$estimate)
    expect_match(output$followup$html, "not adjusted for changes over time")
    expect_match(report()[["results"]], "3 of 3 participants had a follow-up")
    expect_equal(model()$notes, character())
    expect_equal(nrow(sced_plot_now()$data), nrow(data()))
    expect_equal(brinley()$notes, character())
    expect_true(any(grepl("sced_followup(data, time = \"none\")", readLines(output$save_qmd), fixed = TRUE)))

    session$setInputs(followup_linear = TRUE)
    adjusted <- sced_followup(data(), time = "linear")
    expect_equal(tables()[["Follow-up"]][["Estimated mean change"]], adjusted$effect$estimate)
    expect_match(report()[["method"]], "assumed to continue until the follow-up")
    expect_true(any(grepl("sced_followup(data, time = \"linear\")", readLines(output$save_qmd), fixed = TRUE)))

    session$setInputs(example = 1, time = "linear", effect = "immediate")
    expect_null(followup())
    expect_null(tables()[["Follow-up"]])
  })
})

test_that("participants with a baseline trend can be left out in the app", {
  skip_on_cran() # slow
  study <- as.data.frame(withr::with_seed(1, simulate_data(participants = 5, timepoints_a = 5:9, timepoints_b = 10:6)))
  first <- study$Participant == 1 & study$Condition == "A"
  study$Score[first] <- sort(study$Score[first])
  shiny::testServer(app, {
    session$setInputs(level = "model", spread = FALSE, stepped = FALSE, x_label = "", y_label = "", improvement = "unset",
                      important = NA, labels = TRUE, scores = FALSE, baseline = FALSE, unadjusted = FALSE, screen = "results",
                      file = upload(study), time = "linear", effect = "immediate", exclude = "none")
    expect_match(output$model_note$html, "already increasing for 1.*Everyone was kept")
    session$setInputs(exclude = "increasing")
    expected <- sced_multilevel(data(), time = "linear", exclude_baseline_trend = "increasing")
    expect_equal(model()$value$effect, expected$effect)
    expect_equal(expected$effect$k, 5 - sum(expected$baseline_trend$excluded))
    expect_match(output$model_note$html, "are left out")
    expect_match(output$model_note$html, "2 models of these data")
    expect_equal(tables()[["Baseline trend"]][["Left out"]][1], "yes")
    expect_match(tables()$About$Description[2], "exclude_baseline_trend = \"increasing\"", fixed = TRUE)
    expect_match(sced_plot_now()$labels$caption, "Not in the model")
    expect_match(brinley()$value$labels$caption, "Not in the model")
    code <- readLines(output$save_qmd)
    expect_true(any(grepl("effect = \"immediate\", exclude_baseline_trend = \"increasing\")", code, fixed = TRUE)))
    expect_silent(parse(text = knitr::purl(output$save_qmd, tempfile(), quiet = TRUE) |> readLines()))
  })
})
