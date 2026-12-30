# write lines to a temporary .csv file, and return its name
csv <- function(...) {
  file <- withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())
  writeLines(c(...), file, useBytes = TRUE)
  file
}
header <- "Participant,Timepoint,Score,Condition"

test_that("the templates are saved, and can be read once filled in", {
  folder <- withr::local_tempdir()
  excel <- file.path(folder, "data.xlsx")
  expect_message(sced_template(excel), "Saved a template")
  expect_error(sced_template(excel), "already exists")
  expect_message(sced_template(excel, overwrite = TRUE), "Saved")
  expect_error(sced_read(excel), "no data in it yet")
  expect_message(example <- sced_read(excel, sheet = "Example"), "16 scores from 2 participant")
  expect_silent(ggplot2::ggplot_build(sced_plot(example, level = "none")))

  text <- file.path(folder, "data.csv")
  suppressMessages(sced_template(text))
  expect_error(sced_read(text), "no data in it yet")
  cat("1,1,5,A\n1,2,6,B\n", file = text, append = TRUE)
  expect_equal(suppressMessages(sced_read(text))$Score, c(5, 6))
})

test_that("unusable file names are refused", {
  expect_error(sced_template(), "Give the name")
  expect_error(sced_template("data.docx"), "must end in")
  expect_error(sced_template(file.path(tempdir(), "nowhere", "data.csv")), "does not exist")
  expect_error(sced_read(), "Give the name")
  expect_error(sced_read("nowhere.csv"), "file.choose")
  file <- withr::local_tempfile(fileext = ".txt", lines = header)
  expect_error(sced_read(file), "Excel file")
})

test_that("data survive a round trip", {
  file <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(simulated_data, file, row.names = FALSE)
  expect_message(data <- sced_read(file), "180 scores from 6")
  expect_equal(data$Score, simulated_data$Score)
  expect_equal(data$Participant, simulated_data$Participant)
})

test_that("semicolons, decimal commas, and other encodings are understood", {
  data <- suppressMessages(sced_read(csv("Participant;Timepoint;Score;Condition", "J\xfcrg;1;3,5;A", "J\xfcrg;2;1,234;B")))
  expect_equal(data$Score, c(3.5, 1.234))
  expect_equal(data$Participant, rep("J\u00fcrg", 2))

  marked <- suppressMessages(sced_read(csv(paste0("\ufeff", header), "1,1,2,A", "1,2,3,B")))
  expect_equal(marked$Score, 2:3)

  # could be 1.234 or 1234
  expect_error(sced_read(csv(header, "1,1,\"1,234\",A", "1,2,3,B")), "Score must be a number.*row 2")
})

test_that("harmless differences are tidied", {
  suppressMessages(expect_message(
    data <- sced_read(csv(" participant ,TIMEPOINT,score,Condition,Notes", "10,1,2, a ,x", "10,2,3,b,", "", ",,,,",
                          "9,1,1,A,", "9,2,,A,", "9,3,4,B,")),
    "1 row\\(s\\) with missing values"))
  expect_named(data, c("Participant", "Timepoint", "Score", "Condition"))
  expect_equal(data$Participant, c(9, 9, 10, 10))
  expect_equal(data$Condition, c("A", "B", "A", "B"))
})

test_that("errors say which rows to look at", {
  expect_error(sced_read(csv("Participant,Time,Score,Condition", "1,1,1,A")), "no column called Timepoint")
  expect_error(sced_read(csv("Participant,Timepoint,Score,score,Condition", "1,1,1,1,A")), "more than one column")
  expect_error(sced_read(csv(header, "1,1,2,A", ",2,3,B")), "Participant is empty in row 3")
  expect_error(sced_read(csv(header, "1,1,2,A", "", "1,2,missing,B")), "row 4: \"missing\"")
  expect_error(sced_read(csv(header, "1,1,2,baseline", "1,2,3,B")), "Condition must be A or B.*row 2")
  expect_error(sced_read(csv(header, paste0("1,", 1:8, ",x,A"))), "rows 2, 3, 4, 5, 6, and 3 more")
  expect_error(sced_read(csv("")), "no column")
})
