test_that("sced_plot builds without warnings or messages", {
  expect_silent(ggplot2::ggplot_build(sced_plot(simulated_data, level = "median")))
  expect_silent(ggplot2::ggplot_build(sced_plot(simulated_data, show_MAD_interval = TRUE)))
})

test_that("panels are ordered by the start of phase B", {
  data <- rbind(make_case(1:8, 1:4, "late"), make_case(1:3, 1:9, "early"))
  expect_equal(levels(sced_plot(data, level = "median")$data$Participant), c("early", "late"))
})

# Position of each join between panels, as a proportion of the panel's width
join_positions <- function(plot) {
  grDevices::pdf(NULL) # so that no Rplots.pdf is written
  on.exit(grDevices::dev.off())
  table <- ggplot2::ggplotGrob(plot)
  joins <- table$grobs[grepl("^phase-change", table$layout$name)]
  lapply(joins, function(join) as.numeric(join$x)[c(1, 4)])
}

test_that("the stepped line joins each panel's phase change to the next", {
  # phase changes at 8.5, 3.5 and 5.5, so the panels are not in the order of the data
  data <- rbind(make_case(1:8, 1:4, "c"), make_case(1:3, 1:9, "a"), make_case(1:5, 1:7, "b"))
  plot <- sced_plot(data, level = "median")

  # ggplot2 says that the plot's own scale is replaced
  suppressMessages({
    forwards <- plot + ggplot2::scale_x_continuous(limits = c(0, 12), expand = c(0, 0))
    reversed <- plot + ggplot2::scale_x_reverse(limits = c(12, 0), expand = c(0, 0))
  })

  expect_equal(join_positions(forwards), list(c(3.5, 5.5) / 12, c(5.5, 8.5) / 12))
  expect_equal(join_positions(reversed), list(1 - c(3.5, 5.5) / 12, 1 - c(5.5, 8.5) / 12))
})

test_that("panels are joined unless asked not to, and only when there are several", {
  expect_length(join_positions(sced_plot(simulated_data, level = "median")), 5)
  expect_length(join_positions(sced_plot(simulated_data, level = "median", stepped_phase_change = FALSE)), 0)
  expect_length(join_positions(sced_plot(make_case(1:4, 4:7), level = "median")), 0)
})

# The images are in _snaps/sced_plot. If a plot changes on purpose, or because of
# a new version of ggplot2, compare old and new with testthat::snapshot_review("sced_plot/").
# These are not run on CRAN, so a new version of ggplot2 cannot break the package there.
test_that("plots look the same as the saved images", {
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("ggplot2", "4.0.0") # earlier versions draw the axes differently

  vdiffr::expect_doppelganger("several participants", sced_plot(simulated_data, level = "median"))
  vdiffr::expect_doppelganger("MAD interval", sced_plot(simulated_data, show_MAD_interval = TRUE))

  # phase medians of 2 and 7, and a phase change halfway between timepoints 5 and 8
  uneven <- make_case(c(1, 2, 2, 3, 9), c(6, 7, 8, 7))
  uneven$Timepoint <- c(1:5, 8:11)
  vdiffr::expect_doppelganger("gap between phases", sced_plot(uneven, show_MAD_interval = TRUE))

  # no variation, so lines overlap and the interval has no height
  vdiffr::expect_doppelganger("no variation within phases",
                              sced_plot(make_case(rep(2, 5), rep(4, 5)), show_MAD_interval = TRUE))

  vdiffr::expect_doppelganger("modified with ggplot2",
                              sced_plot(make_case(1:4, 4:7), level = "median") + ggplot2::ylab("Symptom severity"))

  vdiffr::expect_doppelganger("separate phase changes",
                              sced_plot(simulated_data, level = "median", stepped_phase_change = FALSE))
  vdiffr::expect_doppelganger("stepped phase change with wide gaps",
                              sced_plot(simulated_data, level = "median") +
                                ggplot2::theme(panel.spacing = ggplot2::unit(25, "pt")))
})

test_that("the default draws the same results as sced_multilevel() and sced_plot_brinley()", {
  multilevel <- sced_multilevel(simulated_data, time = "calendar")
  own <- multilevel$participants
  plot <- sced_plot(simulated_data, time = "calendar")
  drawn <- plot$layers[[length(plot$layers) - 1]]$data
  in_b <- drawn[drawn$Condition == "B", ]

  expect_equal(drawn$estimate[drawn$Condition == "A"], own$mean_A)
  expect_equal(in_b$estimate, own$adjusted_mean_B)
  expect_equal(in_b$lwr, own$mean_A + own$adjusted_ci_lwr)
  expect_equal(in_b$upr, own$mean_A + own$adjusted_ci_upr)
  expect_equal(in_b$estimate, sced_plot_brinley(simulated_data, time = "calendar")$data$score_B)
  expect_equal(c(drawn$start[1:2], drawn$end[1:2]), c(1, 10.5, 10.5, 30))
  expect_match(plot$labels$caption, "multilevel model, adjusted for timepoint")

  # a saved model gives the same plot, also if its changes are inverted
  for (improvement in list(NULL, "lower")) {
    saved <- sced_plot(simulated_data,
                       model = sced_multilevel(simulated_data, time = "calendar", improvement = improvement))
    expect_equal(saved$layers[[length(saved$layers) - 1]]$data, drawn)
  }
})

test_that("the plot says which method it draws", {
  caption <- function(...) sced_plot(simulated_data, ...)$labels$caption
  expect_match(caption(time = "none"), "multilevel model, not adjusted for time")
  expect_match(caption(level = "mean"), "phase means, not adjusted for time")
  expect_match(caption(level = "median"), "phase medians, not adjusted for time")
  expect_null(caption(level = "none"))
  expect_warning(caption(), "`time` was not set")
})

test_that("phase means are drawn, with a warning, if there are too few participants for the model", {
  one <- make_case(1:4, 4:7)
  expect_warning(plot <- sced_plot(one), "mean of each phase instead")
  expect_equal(plot$layers[[length(plot$layers) - 1]]$data$estimate, c(2.5, 5.5))
  expect_match(plot$labels$caption, "phase means, not adjusted for time")
  expect_error(sced_plot(one, time = "linear"), "three participants")
})

test_that("options that contradict each other are errors", {
  multilevel <- sced_multilevel(simulated_data, time = "calendar")
  expect_error(sced_plot(simulated_data, level = "mean", time = "linear"), "can only be used with")
  expect_error(sced_plot(simulated_data, level = "mean", model = multilevel), "can only be used with")
  expect_error(sced_plot(simulated_data, time = "linear", model = multilevel), "fitted with")
  expect_error(sced_plot(simulated_data[-1, ], model = multilevel), "different data")
  expect_error(sced_plot(simulated_data, level = "mean", show_MAD_interval = TRUE), "needs `level")
})

test_that("the default plot looks the same as the saved images", {
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("ggplot2", "4.0.0")
  vdiffr::expect_doppelganger("multilevel model", sced_plot(simulated_data, time = "calendar"))
})
