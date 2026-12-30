skip_if_not_installed("shiny", "1.7.4")
skip_if_not_installed("bslib", "0.6.0")
skip_if_not_installed("writexl")

app <- system.file("app", package = "sced")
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

test_that("sced_app() returns an app", {
  expect_s3_class(sced_app(), "shiny.appobj")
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
  expect_true(helpers$starts_differ(data))
  expect_false(helpers$starts_differ(same_start()))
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
    expect_match(output$model_note$html, "answer the question")
    expect_error(brinley())

    session$setInputs(time = "calendar")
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
    session$setInputs(time = "calendar", file = upload(same_start()))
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
    expect_equal(readxl::excel_sheets(output$save_tables), "About")

    session$setInputs(time = "calendar")
    sheets <- c("Each person", "Mean change", "Design-comparable d", "Variation", "About")
    expect_equal(readxl::excel_sheets(output$save_tables), sheets)
    saved <- readxl::read_excel(output$save_tables, sheet = "Mean change")
    expect_equal(saved[["Estimated mean change"]], model()$value$effect$estimate)
    saved <- readxl::read_excel(output$save_tables, sheet = "Design-comparable d")
    expect_equal(saved[["Design-comparable d"]], model()$value$standardized$estimate[1])
    expect_match(output$person_change$html, "multilevel model")
    expect_error(output$effect_sizes)

    session$setInputs(unadjusted = TRUE)
    expect_match(output$effect_sizes$html, "not adjusted for time")
    expect_true("Effect sizes" %in% readxl::excel_sheets(output$save_tables))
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
