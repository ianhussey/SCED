# The app that sced_app() opens. Helper functions are in R/helpers.R, which Shiny loads by itself.
library(shiny)
library(bslib)

website <- "https://ianhussey.github.io/sced/"

# A closed section below a plot that says what to look for
how_to_read <- function(...) {
  tags$details(
    class = "mb-3",
    tags$summary("How to read this plot"),
    tags$ul(...),
    p("Short phases often show patterns by chance. Use the plot to notice problems, and not to choose another model. If you",
      "look at another model, report both. See",
      a("how to read the plots", href = paste0(website, "articles/sced.html#read-the-plots"), target = "_blank",
        .noWS = "after"), ".")
  )
}

misuses <- a("uses and misuses", href = paste0(website, "articles/uses-and-misuses.html"), target = "_blank")

note <- function(..., type = "info") div(class = paste0("alert alert-", type), role = "status", ...)
plot_height <- function(data) max(360, 130 + 130 * length(unique(data$Participant)))

ui <- page_navbar(
  # keeps each interval on one line
  header = tags$style(".shiny-html-output td { white-space: nowrap; }
                       #variation td:last-child { white-space: normal; }
                       .two-headers table { width: auto; margin-bottom: 0.5rem; }
                       .two-headers th { vertical-align: bottom; }
                       .two-headers th.heading { border-bottom-width: 1px; padding-right: 1.5rem; }"),
  title = "sced",
  id = "screen",
  theme = bs_theme(version = 5),
  fillable = FALSE,

  nav_panel(
    "1. Data", value = "data",
    layout_columns(
      col_widths = c(5, 7),
      div(
        h4("Load your data"),
        p("Fill in the Excel template with one row for each measurement, save it, and load it here."),
        p(downloadButton("template", "Download the template")),
        fileInput("file", "Your file (.xlsx, .xls, or .csv)", accept = c(".xlsx", ".xls", ".csv"), width = "100%"),
        uiOutput("sheet_choice"),
        uiOutput("privacy"),
        p("Or try the app first:"),
        p(actionButton("example", "Use example data")),
        p(a("How to fill in the template", href = paste0(website, "articles/enter-your-data.html"), target = "_blank"))
      ),
      div(
        uiOutput("data_status"),
        tableOutput("data_summary"),
        conditionalPanel(
          "output.can_model",
          h4("Three questions about your study"),
          uiOutput("time_help"),
          radioButtons("time", "Was everyone measured over the same period?", choices = c(Loading = "none"),
                       selected = character(0), width = "100%"),
          radioButtons("effect", "How would you expect the intervention to change scores?", c(
            "At once, when phase B starts" = "immediate", "Gradually, during phase B" = "gradual"),
            selected = character(0), width = "100%"),
          p(class = "text-muted", "If a change builds up gradually, the first answer can badly underestimate it. The second is",
            "less precise. See", a("effects that build up", target = "_blank", .noWS = "after",
                                   href = paste0(website, "articles/multilevel-models.html#effects-that-build-up")), "."),
          radioButtons("exclude", "Should participants be left out if their scores were already improving in phase A?",
                       exclude_choices, width = "100%"),
          p(class = "text-muted", "The default follows the What Works Clearinghouse, which gives such a study a lower rating but",
            "does not remove anyone. Its check for a trend is often wrong if phase A is short. See",
            a("baseline trends", target = "_blank", .noWS = "after",
              href = paste0(website, "articles/analytic-choices.html#baseline-trends")), "."),
          p(strong("Answer these before you look at the results,"), "and preferably preregister your answers, from what you know",
            "about the study and the intervention. Your answers can change the results. Do not try different answers and",
            "report the one with the better result.")
        ),
        uiOutput("data_next")
      )
    )
  ),

  nav_panel(
    "2. Results", value = "results",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        conditionalPanel("output.has_tables", downloadButton("save_tables", "Download all tables (CSV)", class = "w-100")),
        conditionalPanel(
          "output.has_results",
          downloadButton("save_qmd", "Download R code (Quarto)", class = "w-100"),
          p(class = "text-muted small mt-2", "The code reproduces these results from your data file.")
        ),
        radioButtons("improvement", "Which scores are an improvement?",
                     c("Do not mark" = "unset", "Higher scores" = "higher", "Lower scores" = "lower")),
        numericInput("important", "Smallest change that matters, in points (optional)", NA, min = 0),
        p(class = "text-muted small", "Choose this before you look at the results, from previous research or clinical",
          "judgement."),
        accordion(
          open = FALSE,
          accordion_panel(
            "Scores over time",
            radioButtons("level", "Show each phase's", c("Mean, from the multilevel model" = "model",
                                                         "Median and trend" = "median", "Scores only" = "none")),
            conditionalPanel("input.level == 'median'",
                             checkboxInput("spread", "Shade the spread around each median", FALSE)),
            checkboxInput("stepped", "Join the phase changes into one stepped line", FALSE),
            textInput("x_label", "Label of the horizontal axis", "Timepoint"),
            textInput("y_label", "Label of the vertical axis", "Score")
          ),
          accordion_panel(
            "Modified Brinley plot",
            checkboxInput("labels", "Label participants", TRUE),
            checkboxInput("scores", "Show every score", FALSE),
            checkboxInput("baseline", "Check for change during the baseline instead", FALSE)
          ),
          accordion_panel(
            "More tables",
            checkboxInput("unadjusted", "Effect sizes that are not adjusted for time: medians, Ruscio's A, and Hedges' g",
                          FALSE),
            checkboxInput("variation_ci", paste("Confidence intervals for how much participants varied (takes a few",
                                                "seconds, or up to a minute on the website)"), FALSE)
          )
        )
      ),

      uiOutput("model_note"),

      conditionalPanel(
        "output.has_data",
        h4("Scores over time"),
        plotOutput("plot", height = "auto"),
        how_to_read(
          tags$li(strong("Level:"), "are the scores in phase B mostly higher or lower than in phase A?"),
          tags$li(strong("Trend:"), "were scores already changing in phase A, in the same direction as afterwards? Then the",
                  "change may be a continuation."),
          tags$li(strong("How soon scores change:"), "do they jump when phase B starts, or drift during it? A drift suggests",
                  "an effect that builds up gradually."),
          tags$li(strong("When scores change:"), "with staggered starts, do they change when each person's own phase B starts,",
                  "or at the same time for everyone? The latter suggests a shared cause other than the intervention."),
          tags$li(strong("Variability and overlap:"), "how much do the scores of the two phases overlap, and does the spread",
                  "differ between them?"),
          tags$li(strong("Unusual scores:"), "check single extreme scores for errors in the data. Do not remove a score only",
                  "because it is extreme.")
        ),
        p(downloadButton("save_plot", "Download plot"))
      ),

      uiOutput("person_change"),
      uiOutput("effect_sizes"),

      conditionalPanel(
        "output.has_data",
        h4(textOutput("brinley_title", inline = TRUE)),
        p(textOutput("brinley_help", inline = TRUE), "See",
          a("Blampied (2017)", href = "https://doi.org/10.1016/j.beth.2016.09.002", target = "_blank"), "and",
          a("Manolov and Tanious (2022)", href = "https://doi.org/10.1177/0145445520982969", target = "_blank", .noWS = "after"),
          "."),
        uiOutput("brinley_notes"),
        plotOutput("brinley", height = "560px"),
        how_to_read(
          tags$li(strong("The diamond and its interval:"), "how large is the mean change, and how precisely is it known? If the",
                  "interval crosses the diagonal, no change on average is compatible with the data. This does not show that",
                  "there was no change."),
          tags$li(strong("The spread of the points:"), "if they are about equally far from the diagonal, people changed by",
                  "similar amounts. Some of the spread is always chance."),
          tags$li(strong("Differences along the diagonal:"), "people with extreme scores in phase A often change more.",
                  "Regression to the mean alone can cause this."),
          tags$li(strong("Single points far from the others:"), "look at these people in the plot of scores over time.")
        ),
        p(downloadButton("save_brinley", "Download plot"))
      ),

      uiOutput("result"),
      conditionalPanel(
        "output.has_followup",
        h4("Follow-up"),
        checkboxInput("followup_linear", paste("Adjust for a straight trend over time that continues until the follow-up.",
                                               "Decide before you look at the results"), FALSE, width = "100%"),
        uiOutput("followup")
      ),

      conditionalPanel(
        "output.has_report",
        h4("Check the model"),
        p("These are the differences between the scores and what the model expects."),
        tags$ul(
          tags$li(strong("Time since the start of phase B:"), "the blue line should stay close to zero. If it is below zero",
                  "just after the start and rises later, or the reverse, the change may have been gradual."),
          tags$li(strong("Expected score:"), "points should be spread equally from left to right. If they fan out, scores vary",
                  "more when they are higher, as counts often do."),
          tags$li(strong("Normal distribution:"), "points should be close to the line. Points far from it are unusual scores.",
                  "Check them for errors.")),
        p("Few participants often look irregular by chance, so look only for clear patterns. If there is a problem, still report",
          "the model that you planned, and describe the problem next to it."),
        plotOutput("residuals", height = "760px"),
        p(downloadButton("save_residuals", "Download plot"))
      ),

      uiOutput("report"),
      uiOutput("design")
    )
  ),

  nav_spacer(),
  nav_item(a("Documentation", href = website, target = "_blank"))
)

server <- function(input, output, session) {

  loaded <- reactiveVal(NULL)
  # the results of each model that was shown for these data
  viewed <- reactiveVal(NULL)

  # New data: the questions about the previous data have to be answered again
  use_data <- function(result) {
    loaded(result)
    viewed(NULL)
    data <- result$value
    updateRadioButtons(session, "improvement", selected = "unset")
    updateNumericInput(session, "important", value = NA)
    updateCheckboxInput(session, "baseline", value = FALSE)
    if (!is.null(data)) {
      question <- time_question(data)
      updateCheckboxInput(session, "stepped", value = starts_differ(data))
      updateRadioButtons(session, "time", label = question$label, choices = question$choices, selected = character(0))
      updateRadioButtons(session, "effect", selected = character(0))
      updateRadioButtons(session, "exclude", selected = "none")
    }
  }

  data <- reactive({
    validate(need(loaded(), "Load your data on the first screen."),
             if (!is.null(loaded())) need(loaded()$value, "Your file could not be loaded. See the first screen."))
    loaded()$value
  })

  # Data ----------------------------------------------------------------------------------------------------------------

  output$template <- downloadHandler("my_data.xlsx", function(file) {
    file.copy(system.file("extdata", "sced_template.xlsx", package = "sced", mustWork = TRUE), file, overwrite = TRUE)
  })

  output$privacy <- renderUI({
    text <- privacy_text(in_browser = identical(R.version$os, "emscripten"), session$clientData$url_hostname)
    if (!is.null(text)) p(class = "text-muted", text)
  })

  sheets <- reactive(file_sheets(req(input$file)$datapath))

  output$sheet_choice <- renderUI({
    if (length(sheets()) > 1) {
      selectInput("sheet", "Sheet", sheets(), selected = if ("Data" %in% sheets()) "Data" else sheets()[1])
    }
  })

  observeEvent(list(input$file, input$sheet), {
    file <- req(input$file)
    # a new file can arrive before the choice of its sheet is updated
    sheet <- if (isTRUE(input$sheet %in% sheets())) input$sheet else if ("Data" %in% sheets()) "Data" else 1
    use_data(c(collect(sced::sced_read(file$datapath, sheet = sheet)), source = file$name,
               read = list(list(file = file$name, sheet = if (length(sheets()) > 1) sheet))))
  })

  observeEvent(input$example, {
    use_data(list(value = as.data.frame(sced::simulated_data), notes = character(), error = NULL,
                  source = "Example data, from six simulated participants"))
  })

  output$data_status <- renderUI({
    result <- req(loaded())
    tagList(
      h4(result$source),
      if (!is.null(result$error)) note(strong("This file could not be loaded. "), result$error, type = "danger"),
      lapply(result$notes, note)
    )
  })

  output$data_summary <- renderTable(describe_data(req(loaded()$value)), striped = TRUE)

  output$data_next <- renderUI({
    req(loaded()$value)
    tagList(p("Check that the table is what you expect."), actionButton("to_results", "See the results", class = "btn-primary"))
  })
  observeEvent(input$to_results, nav_select("screen", "results"))

  # Plot ----------------------------------------------------------------------------------------------------------------

  sced_plot_now <- reactive({
    options <- list(data(), stepped_phase_change = input$stepped)
    if (input$level != "model") {
      options$level <- input$level
      options$show_MAD_interval <- input$level == "median" && input$spread
    } else if (!is.null(model_problem(data()))) {
      options$level <- "mean"
    } else if (!answered() || is.null(model()$value)) {
      options$level <- "none"
    } else {
      options$model <- model()$value
    }
    collect(do.call(sced::sced_plot, options))$value + ggplot2::labs(x = input$x_label, y = input$y_label)
  })


  output$plot <- renderPlot(sced_plot_now(), res = 96, height = function() {
    if (is.null(loaded()$value)) 100 else plot_height(loaded()$value)
  }, alt = "One panel per participant, with their scores over time")

  output$save_plot <- downloadHandler("sced_plot.png", function(file) {
    ggplot2::ggsave(file, sced_plot_now(), device = "png", width = 7, height = plot_height(data()) / 96, dpi = 300,
                    limitsize = FALSE)
  })

  # Mean change ---------------------------------------------------------------------------------------------------------

  # why there are no results of the model, or NULL if there are
  model_note <- reactive({
    problem <- model_problem(data())
    if (!is.null(problem)) {
      note(problem, type = "warning")
    } else if (!answered()) {
      note("To see the results of the model, answer the questions about your study ", tags$a("on the data screen",
           href = "#", onclick = "Shiny.setInputValue('to_question', Math.random()); return false;", .noWS = "after"), ".")
    } else if (!is.null(model()$error)) {
      note(model()$error, type = "danger")
    }
  })
  observeEvent(input$to_question, nav_select("screen", "data"))

  output$model_note <- renderUI({
    if (!is.null(model_note())) return(model_note())
    tagList(
      note(describe_trends(model()$value$baseline_trend, exclude())),
      if (input$time == "none") {
        note("Not adjusted for time. Anything that changes everyone's scores, such as natural recovery, is counted as part",
             " of the change.", type = "warning")
      },
      if (NROW(viewed()) > 1) {
        note(paste("You have looked at", nrow(viewed()), "models of these data. Report all of them, and say which one you had",
                   "planned."),
             tags$ul(class = "mb-0", lapply(describe_viewed(viewed()), tags$li)), type = "warning")
      })
  })

  # only what was on the screen counts
  observe({
    req(input$screen == "results", is.null(model_note()))
    row <- viewed_model(model()$value$effect, input$time, input$effect, exclude())
    earlier <- isolate(viewed())
    if (!any(earlier$Model == row$Model)) viewed(rbind(earlier, row))
  })

  output$time_help <- renderUI({
    question <- time_question(req(loaded()$value))
    if (is.null(model_problem(loaded()$value)) && !is.null(question$help)) note(question$help, type = "warning")
  })

  # there is nothing to ask if the model cannot be used, or before there is data
  output$can_model <- reactive(!is.null(loaded()$value) && is.null(model_problem(loaded()$value)))
  output$has_data <- reactive(!is.null(loaded()$value))
  # an answer to the question about the previous data can still be here for a moment
  answered <- reactive({
    isTRUE(input$time %in% time_question(data())$choices) && isTRUE(input$effect %in% c("immediate", "gradual"))
  })
  # the results depend on the questions, if the model can be used
  has_results <- reactive({
    data <- loaded()$value
    !is.null(data) && (!is.null(model_problem(data)) || answered())
  })
  output$has_results <- reactive(has_results())
  output$has_tables <- reactive(has_results() && length(tables()) > 1)
  outputOptions(output, "has_results", suspendWhenHidden = FALSE)
  outputOptions(output, "has_tables", suspendWhenHidden = FALSE)
  outputOptions(output, "can_model", suspendWhenHidden = FALSE)
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)

  # whom to leave out because of a baseline trend
  exclude <- reactive(if (is.null(input$exclude)) "none" else input$exclude)

  # fitted once, for both the text and the plot
  model <- reactive({
    req(answered())
    collect(sced::sced_multilevel(main_phases(data()), time = input$time, effect = input$effect,
                                  exclude_baseline_trend = exclude()))
  })

  output$result <- renderUI({
    req(loaded()$value)
    req(is.null(model_note()))
    text <- describe_effect(model()$value$effect, input$time, model()$value$slope)
    tagList(
      h4("Mean change"),
      card(card_body(
        p(strong(text[1])),
        lapply(text[-1], p),
        p("This does not by itself show that the intervention caused the change. See", misuses, "of these designs."),
        two_header_table(
          cbind(show_table(mean_change_table(model()$value$effect), model()$value$effect$se)[-1],
                show_table(standardized_table(model()$value$standardized))),
          list(`Estimated mean change` = c("Estimate", "SE", "df", "p", "95% CI", "95% PI"),
               `Design-comparable d` = c("Estimate", "95% CI", "95% PI"))),
        p(class = "text-muted small", paste0("From ", model()$value$effect$k, " participants. SE is the standard error, CI the ",
          "confidence interval of the mean, and PI the prediction interval for the change of a new, similar participant.")),
        p(class = "text-muted small", "Design-comparable d is the mean change divided by the standard deviation between",
          "single scores of different people. It is akin to Cohen's d in a group study. See",
          a("Pustejovsky, Hedges, and Shadish (2014)", href = "https://doi.org/10.3102/1076998614547577", target = "_blank"),
          "and", a("how sced calculates it", href = paste0(website, "articles/standardized-effects.html"),
                   target = "_blank", .noWS = "after"), "."),
        if (!is.null(model()$value$slope)) {
          tagList(h5("How fast the change grew, per timepoint in phase B"),
                  renderTable(show_table(growth_table(model()$value$slope), model()$value$slope$se)))
        },
        h5("How much participants varied"),
        tableOutput("variation"),
        uiOutput("variation_error"),
        p(downloadButton("save_mean_change", "Mean change (CSV)"), downloadButton("save_variation", "Variation (CSV)"))
      ))
    )
  })

  # slow, so only if asked for
  variation_intervals <- reactive({
    if (isTRUE(input$variation_ci)) collect(sced::sced_variation(model()$value))
  })
  variation_now <- reactive({
    variation_table(model()$value$variation, model()$value$standardized, variation_intervals()$value)
  })
  output$variation <- renderTable({
    shown <- show_table(variation_now())
    shown[shown == "NA"] <- ""
    shown
  }, striped = TRUE)
  output$variation_error <- renderUI({
    if (!is.null(variation_intervals()$error)) note("The confidence intervals could not be calculated.", type = "warning")
  })

  # Follow-up -----------------------------------------------------------------------------------------------------------

  output$has_followup <- reactive(!is.null(loaded()$value) && is.null(model_note()) && any(data()$Condition == "FU"))
  outputOptions(output, "has_followup", suspendWhenHidden = FALSE)

  # NULL if there is no follow-up
  followup_time <- reactive(if (isTRUE(input$followup_linear)) "linear" else "none")
  followup <- reactive({
    if (any(data()$Condition == "FU")) {
      collect(sced::sced_followup(data(), time = followup_time(), exclude_baseline_trend = exclude()))
    }
  })
  output$followup <- renderUI({
    req(loaded()$value)
    req(is.null(model_note()), followup())
    effect <- followup()$value$effect
    if (is.null(effect)) return(note(followup()$error, type = "warning"))
    tagList(
      p(paste0("How much the average participant's scores at follow-up differed from the baseline (phase A), ",
               describe_followup_time(followup_time()), ". A positive change means that scores were higher at follow-up.")),
      two_header_table(show_table(mean_change_table(effect), effect$se)[-1],
                       list(`Estimated mean change` = c("Estimate", "SE", "df", "p", "95% CI", "95% PI"))),
      p(class = "text-muted small", paste0("From ", effect$k, " participants.")),
      p(downloadButton("save_followup", "Download table (CSV)")),
      if (followup_time() == "none") {
        note("Not adjusted for time. Anything else that happened since the baseline, such as natural recovery, is counted as",
             " part of the change.", type = "warning")
      } else {
        note("These data cannot check that the trend continued in a straight line until the follow-up. If you looked at the",
             " result with and without this adjustment, report both.", type = "warning")
      },
      lapply(followup()$notes, note))
  })

  # Writing up ----------------------------------------------------------------------------------------------------------

  has_report <- reactive({
    !is.null(loaded()$value) && is.null(model_note()) &&
      all(is.finite(unlist(model()$value$effect[c("estimate", "ci_lwr", "ci_upr")])))
  })
  output$has_report <- reactive(has_report())
  outputOptions(output, "has_report", suspendWhenHidden = FALSE)

  residual_plot <- reactive(sced::sced_plot_residuals(model()$value))
  output$residuals <- renderPlot({
    req(has_report())
    residual_plot()
  }, res = 96, alt = "Three panels of the differences between the scores and what the model expects")
  output$save_residuals <- downloadHandler("model_check.png", function(file) {
    ggplot2::ggsave(file, residual_plot(), device = "png", width = 6, height = 7.5, dpi = 300)
  })

  report <- reactive({
    req(has_report())
    current <- viewed_model(model()$value$effect, input$time, input$effect, exclude())$Model
    report_text(model()$value$report, viewed(), current, followup()$value$report)
  })
  output$report <- renderUI({
    req(has_report())
    tagList(
      h4("Text for your article"),
      p("Edit this before you use it. Replace \"points\" with the units of your scores, and complete the part in square",
        "brackets."),
      card(card_body(h5("Method"), p(report()[["method"]]), h5("Results"), p(report()[["results"]]))),
      p(downloadButton("save_report", "Download text"))
    )
  })
  output$save_report <- downloadHandler("report.txt", function(file) save_text(report(), file), "text/plain")

  design <- reactive(sced::sced_design(data()))
  output$design <- renderUI({
    req(loaded()$value)
    table <- design_table(design()$phases)
    table[] <- lapply(table, format, drop0trailing = TRUE, trim = TRUE)
    tagList(
      h4("The design"),
      p(describe_design(design()$summary)),
      renderTable(table, striped = TRUE),
      p(downloadButton("save_design", "Download table (CSV)")),
      p(class = "text-muted", "Report this too, with your reasons for the length of the phases, how starts were assigned, and",
        "the time between measurements. The What Works Clearinghouse's highest rating for a multiple baseline study needs at",
        "least three different starts, 6 scores in each first baseline, and 5 in each later phase. See",
        a("how to write up a study", href = paste0(website, "articles/sced.html#write-up-the-study"), target = "_blank"),
        "and", a("what reporting guidelines ask for", href = paste0(website, "articles/guidelines.html"),
                 target = "_blank", .noWS = "after"), ".")
    )
  })

  brinley <- reactive({
    important <- input$important
    important <- if (isTRUE(is.finite(important))) important
    validate(need(is.null(important) || important > 0, "The smallest change that matters must be above zero."))

    options <- list(data = main_phases(data()), show_data = input$scores, label = input$labels, important_change = important,
                    improvement = if (input$improvement != "unset") input$improvement)
    can_model <- is.null(model_problem(data()))
    if (!can_model) options$pooled <- "none"
    if (input$baseline) {
      options$compare <- "baseline"
    } else if (can_model) {
      validate(need(answered(), ""))
      validate(need(model()$value, "There is no plot, because the model could not be fitted."))
      options$model <- model()$value
    }
    result <- collect(do.call(sced::sced_plot_brinley, options))
    validate(need(result$value, result$error))
    result
  })

  output$brinley_notes <- renderUI({
    # if there is no plot, the space for it says why
    req(tryCatch(brinley(), error = function(e) NULL))
    lapply(brinley()$notes, note)
  })
  output$brinley_title <- renderText({
    if (input$baseline) "Modified Brinley plot of the baseline" else "Modified Brinley plot"
  })
  output$brinley_help <- renderText({
    paste("Each point is a participant.", if (input$baseline) {
      "Points on the diagonal did not change from the first to the second half of phase A."
    } else {
      "Points on the diagonal did not change from phase A to phase B."
    })
  })
  output$brinley <- renderPlot(brinley()$value, res = 96, alt = paste(
    "Modified Brinley plot. Each point is a participant, and points on the diagonal did not change"))

  # Each person ---------------------------------------------------------------------------------------------------------

  output$person_change <- renderUI({
    req(loaded()$value)
    req(is.null(model_note()))
    table <- person_change_table(model()$value$participants)
    tagList(
      h4("Each person's change"),
      p(paste0("The multilevel model's estimate of how much each person's mean changed from A to B, ",
               describe_adjustment(input$time), ". ", describe_buildup(input$effect), " Positive changes mean that scores were higher in B.")),
      two_header_table(show_table(table, model()$value$effect$se),
                       list(Participant = NULL, `Estimated change` = c("Estimate", "95% CI"),
                            `Within-person standardized change` = c("Estimate", "95% CI"))),
      p(downloadButton("save_each_person", "Download table (CSV)")),
      p(class = "text-muted", "The within-person standardized change is the change divided by the standard deviation of one",
        "person's scores. It is not comparable with Cohen's d, or with the design-comparable d of the mean change."),
      p("Do not count how many people changed to judge whether there was a change overall. Use the mean change for that."),
      if (anyNA(table[["Estimated change"]])) note("Changes without a number cannot be separated from time in this design.")
    )
  })

  # the older method, which ignores time, is only used if asked for
  effect_sizes <- reactive(collect(sced::sced_analysis(main_phases(data()))))
  output$effect_sizes <- renderUI({
    req(loaded()$value, input$unadjusted)
    result <- effect_sizes()
    if (!is.null(result$error)) return(note(result$error, type = "danger"))
    tagList(
      h4("Effect sizes, not adjusted for time"),
      p("These describe each person's data alone. They count any change over time as part of the difference between A and B,",
        "so they can disagree with the results of the model."),
      two_header_table(show_table(effect_size_table(result$value)),
                       list(Participant = NULL, `Difference in medians` = NULL, `Ruscio's A` = c("Estimate", "95% CI"),
                            `Hedges' g` = c("Estimate", "95% CI"))),
      p(downloadButton("save_effect_sizes", "Download table (CSV)")),
      p(class = "text-muted", "Ruscio's A is the probability that a random score from B is higher than one from A, and 0.5",
        "means no difference. Hedges' g is the difference in means, in standard deviations of that person's scores."),
      lapply(result$notes, note)
    )
  })

  # Downloads of the results --------------------------------------------------------------------------------------------

  tables <- reactive({
    fit <- if (is.null(model_problem(data())) && answered()) model()$value
    result <- list(
      `Each person` = if (!is.null(fit)) person_change_table(fit$participants),
      `Effect sizes` = if (isTRUE(input$unadjusted) && !is.null(effect_sizes()$value)) effect_size_table(effect_sizes()$value),
      `Mean change` = if (!is.null(fit)) cbind(mean_change_table(fit$effect), standardized_table(fit$standardized)),
      Growth = if (!is.null(fit$slope)) growth_table(fit$slope),
      Variation = if (!is.null(fit)) variation_now(),
      `Follow-up` = if (!is.null(fit) && !is.null(followup()$value)) mean_change_table(followup()$value$effect),
      Design = if (has_results()) design_table(design()$phases),
      About = about_table(loaded()$source, if (!is.null(fit)) input$time, if (!is.null(fit)) input$effect,
                          isTRUE(input$unadjusted), exclude()),
      `Baseline trend` = if (!is.null(fit)) baseline_trend_table(fit$baseline_trend),
      `Models viewed` = if (NROW(viewed()) > 1) viewed())
    result[!vapply(result, is.null, logical(1))]
  })
  output$save_tables <- downloadHandler("sced_tables.zip", function(file) save_zip(tables(), file), "application/zip")
  save_table <- function(name) {
    downloadHandler(paste0(csv_name(name), ".csv"), function(file) save_csv(tables()[[name]], file), "text/csv")
  }
  output$save_each_person <- save_table("Each person")
  output$save_effect_sizes <- save_table("Effect sizes")
  output$save_mean_change <- save_table("Mean change")
  output$save_variation <- save_table("Variation")
  output$save_followup <- save_table("Follow-up")
  output$save_design <- downloadHandler("design.csv", function(file) save_csv(design_table(design()$phases), file), "text/csv")

  output$save_qmd <- downloadHandler("sced_results.qmd", function(file) {
    fit <- if (is.null(model_problem(data()))) model()$value
    settings <- list(
      time = if (!is.null(fit)) input$time, effect = if (!is.null(fit)) input$effect,
      exclude = if (!is.null(fit) && exclude() != "none") exclude(), viewed = viewed(), level = input$level, spread = input$spread, stepped = input$stepped,
      x_label = input$x_label, y_label = input$y_label, height = plot_height(data()),
      improvement = if (input$improvement != "unset") input$improvement,
      important = if (isTRUE(is.finite(input$important))) input$important,
      labels = input$labels, scores = input$scores, baseline = input$baseline, unadjusted = isTRUE(input$unadjusted),
      variation_ci = isTRUE(input$variation_ci), followup = if (!is.null(fit) && !is.null(followup()$value)) followup_time(),
      digits = if (is.null(fit)) 2 else decimals(fit$effect$se))
    writeLines(enc2utf8(qmd_code(c(loaded()$read, settings))), file, useBytes = TRUE)
  })

  output$save_brinley <- downloadHandler("brinley_plot.png", function(file) {
    ggplot2::ggsave(file, brinley()$value, device = "png", width = 6, height = 6.3, dpi = 300)
  })
}

shinyApp(ui, server)
