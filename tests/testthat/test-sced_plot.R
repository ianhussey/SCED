test_that("sced_plot builds without warnings or messages", {
  expect_silent(ggplot2::ggplot_build(sced_plot(simulated_data)))
  expect_silent(ggplot2::ggplot_build(sced_plot(simulated_data, show_MAD_interval = TRUE)))
})

test_that("panels are ordered by the start of phase B", {
  data <- rbind(make_case(1:8, 1:4, "late"), make_case(1:3, 1:9, "early"))
  expect_equal(levels(sced_plot(data)$data$Participant), c("early", "late"))
})

# The images are in _snaps/sced_plot. If a plot changes on purpose, or because of
# a new version of ggplot2, compare old and new with testthat::snapshot_review("sced_plot/").
# These are not run on CRAN, so a new version of ggplot2 cannot break the package there.
test_that("plots look the same as the saved images", {
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("ggplot2", "4.0.0") # earlier versions draw the axes differently

  vdiffr::expect_doppelganger("several participants", sced_plot(simulated_data))
  vdiffr::expect_doppelganger("MAD interval", sced_plot(simulated_data, show_MAD_interval = TRUE))

  # phase medians of 2 and 7, and a phase change halfway between timepoints 5 and 8
  uneven <- make_case(c(1, 2, 2, 3, 9), c(6, 7, 8, 7))
  uneven$Timepoint <- c(1:5, 8:11)
  vdiffr::expect_doppelganger("gap between phases", sced_plot(uneven, show_MAD_interval = TRUE))

  # no variation, so lines overlap and the interval has no height
  vdiffr::expect_doppelganger("no variation within phases",
                              sced_plot(make_case(rep(2, 5), rep(4, 5)), show_MAD_interval = TRUE))

  vdiffr::expect_doppelganger("modified with ggplot2",
                              sced_plot(make_case(1:4, 4:7)) + ggplot2::ylab("Symptom severity"))
})
