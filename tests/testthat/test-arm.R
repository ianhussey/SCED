two_arms <- function(column = "Arm") {
  data <- simulate_data(participants = 6, timepoints_a = 5, timepoints_b = 5)
  data[[column]] <- ifelse(data$Participant <= 3, "control", "intervention")
  data
}

test_that("a column with the arms of a trial gives a warning", {
  expect_warning(sced_multilevel(two_arms(), time = "none"), "`Arm` is ignored.*estimating-efficacy")
  expect_warning(check_sced_data(two_arms("Treatment group")), "`Treatment group` is ignored")
  expect_warning(check_sced_data(two_arms("GROUP")), "`GROUP` is ignored")
})

test_that("other columns give no warning", {
  expect_no_warning(check_sced_data(two_arms("Site")))

  one_arm <- two_arms()
  one_arm$Arm <- "intervention"
  expect_no_warning(check_sced_data(one_arm))

  # describes phases, not people
  phases <- two_arms()
  phases$Arm <- ifelse(phases$Condition == "A", "no", "yes")
  expect_no_warning(check_sced_data(phases))

  no_arm <- two_arms()
  no_arm$Arm <- NA
  expect_no_warning(check_sced_data(no_arm))
})

test_that("the warning is given once per call, also by the plots", {
  count_warnings <- function(code) {
    n <- 0
    withCallingHandlers(code, warning = function(w) {
      if (grepl("is ignored", conditionMessage(w))) n <<- n + 1
      invokeRestart("muffleWarning")
    })
    n
  }
  expect_equal(count_warnings(sced_plot(two_arms(), time = "none")), 1)
  expect_equal(count_warnings(sced_plot_brinley(two_arms(), time = "none")), 1)
})

test_that("sced_read() warns about arms, and returns the usual columns", {
  file <- withr::local_tempfile(fileext = ".csv")
  data <- two_arms("arm ")
  names(data)[names(data) == "Score"] <- "score"
  utils::write.csv(data, file, row.names = FALSE)
  expect_warning(read <- suppressMessages(sced_read(file)), "is ignored")
  expect_named(read, c("Participant", "Timepoint", "Score", "Condition"))
  expect_equal(read$Score, data$score)
})
