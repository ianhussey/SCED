test_that("sced_plot builds without warnings or messages", {
  expect_silent(ggplot2::ggplot_build(sced_plot(simulated_data)))
  expect_silent(ggplot2::ggplot_build(sced_plot(simulated_data, show_MAD_interval = TRUE)))
})

test_that("panels are ordered by the start of phase B", {
  data <- rbind(make_case(1:8, 1:4, "late"), make_case(1:3, 1:9, "early"))
  expect_equal(levels(sced_plot(data)$data$Participant), c("early", "late"))
})
