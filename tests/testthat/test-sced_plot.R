test_that("sced_plot builds without warnings or messages", {
  expect_silent(ggplot2::ggplot_build(sced_plot(simulated_data)))
  expect_silent(ggplot2::ggplot_build(sced_plot(simulated_data, show_MAD_interval = TRUE)))
})

test_that("panels are ordered by the start of phase B", {
  data <- rbind(make_case(1:8, 1:4, "late"), make_case(1:3, 1:9, "early"))
  expect_equal(levels(sced_plot(data)$data$Participant), c("early", "late"))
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
  plot <- sced_plot(data, stepped_phase_change = TRUE)

  # ggplot2 says that the plot's own scale is replaced
  suppressMessages({
    forwards <- plot + ggplot2::scale_x_continuous(limits = c(0, 12), expand = c(0, 0))
    reversed <- plot + ggplot2::scale_x_reverse(limits = c(12, 0), expand = c(0, 0))
  })

  expect_equal(join_positions(forwards), list(c(3.5, 5.5) / 12, c(5.5, 8.5) / 12))
  expect_equal(join_positions(reversed), list(1 - c(3.5, 5.5) / 12, 1 - c(5.5, 8.5) / 12))
})

test_that("panels are only joined when asked, and when there are several", {
  expect_length(join_positions(sced_plot(simulated_data)), 0)
  expect_length(join_positions(sced_plot(make_case(1:4, 4:7), stepped_phase_change = TRUE)), 0)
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

  vdiffr::expect_doppelganger("stepped phase change", sced_plot(simulated_data, stepped_phase_change = TRUE))
  vdiffr::expect_doppelganger("stepped phase change with wide gaps",
                              sced_plot(simulated_data, stepped_phase_change = TRUE) +
                                ggplot2::theme(panel.spacing = ggplot2::unit(25, "pt")))
})
