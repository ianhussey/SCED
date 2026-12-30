# The app that sced_app() opens. Helper functions are in R/helpers.R, which Shiny loads by itself.
library(shiny)
library(bslib)

website <- "https://ianhussey.github.io/sced/"
misuses <- a("uses and misuses", href = paste0(website, "articles/uses-and-misuses.html"), target = "_blank")

note <- function(..., type = "info") div(class = paste0("alert alert-", type), role = "status", ...)
plot_height <- function(data) max(360, 130 + 130 * length(unique(data$Participant)))

ui <- page_navbar(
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
        p("Or try the app first:"),
        p(actionButton("example", "Use example data")),
        uiOutput("privacy"),
        p(a("How to fill in the template", href = paste0(website, "articles/enter-your-data.html"), target = "_blank"))
      ),
      div(
        uiOutput("data_status"),
        tableOutput("data_summary"),
        conditionalPanel(
          "output.can_model",
          h4("One question about your study"),
          uiOutput("time_help"),
          radioButtons("time", "Was everyone measured over the same period?", choices = c(Loading = "none"),
                       selected = character(0), width = "100%"),
          p(class = "text-muted", "All plots and tables use your answer. It can change the results, so the app does not",
            "choose for you.")
        ),
        uiOutput("data_next")
      )
    )
  ),

  nav_panel(
    "2. Plot", value = "plot",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        radioButtons("level", "Show each phase's", c("Mean, from the multilevel model" = "model", "Median and trend" = "median",
                                                     "Scores only" = "none")),
        conditionalPanel("input.level == 'median'",
                         checkboxInput("spread", "Shade the spread around each median", FALSE)),
        checkboxInput("stepped", "Join the phase changes into one stepped line", FALSE),
        textInput("x_label", "Label of the horizontal axis", "Timepoint"),
        textInput("y_label", "Label of the vertical axis", "Score"),
        downloadButton("save_plot", "Download plot")
      ),
      uiOutput("plot_notes"),
      plotOutput("plot", height = "auto")
    )
  ),

  nav_panel(
    "3. Mean change", value = "change",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        radioButtons("improvement", "Which scores are an improvement?",
                     c("Do not mark" = "unset", "Higher scores" = "higher", "Lower scores" = "lower")),
        numericInput("important", "Smallest change that matters, in points (optional)", NA, min = 0),
        p(class = "text-muted small", "Choose this before you look at the results, from previous research or clinical",
          "judgement."),
        checkboxInput("labels", "Label participants", TRUE),
        checkboxInput("scores", "Show every score", FALSE),
        checkboxInput("baseline", "Check for change during the baseline instead", FALSE),
        downloadButton("save_brinley", "Download plot"),
        downloadButton("save_tables", "Download tables (Excel)")
      ),
      uiOutput("result"),
      uiOutput("brinley_notes"),
      plotOutput("brinley", height = "560px")
    )
  ),

  nav_panel(
    "4. Each person", value = "person",
    h4("Each person's change"),
    uiOutput("person_change"),
    h4("Effect sizes, not adjusted for time"),
    p("These describe each person's data alone. They count any change over time as part of the difference between A and B,",
      "so they can disagree with the table above."),
    uiOutput("effect_sizes"),
    p(class = "text-muted", "Ruscio's A is the probability that a random score from B is higher than one from A, and 0.5 means",
      "no difference. Hedges' g is the difference in means, in standard deviations of that person's scores."),
    p("Do not count how many people changed to judge whether there was a change overall. Use the mean change for that."),
    p(downloadButton("save_tables_too", "Download tables (Excel)"))
  ),

  nav_spacer(),
  nav_item(a("Documentation", href = website, target = "_blank"))
)

server <- function(input, output, session) {

  loaded <- reactiveVal(NULL)

  # New data: the questions about the previous data have to be answered again
  use_data <- function(result) {
    loaded(result)
    data <- result$value
    updateRadioButtons(session, "improvement", selected = "unset")
    updateNumericInput(session, "important", value = NA)
    updateCheckboxInput(session, "baseline", value = FALSE)
    if (!is.null(data)) {
      question <- time_question(data)
      updateCheckboxInput(session, "stepped", value = starts_differ(data))
      updateRadioButtons(session, "time", label = question$label, choices = question$choices, selected = character(0))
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
    # true in a browser (webR) and with sced_app(), but not if someone puts the app on a server
    on_this_computer <- identical(R.version$os, "emscripten") ||
      isTRUE(session$clientData$url_hostname %in% c("127.0.0.1", "localhost"))
    if (on_this_computer) p(class = "text-muted", "Your data stays on your computer. It is not uploaded anywhere.")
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
    use_data(c(collect(sced::sced_read(file$datapath, sheet = sheet)), source = file$name))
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
    tagList(p("Check that the table is what you expect."), actionButton("to_plot", "Next: plot", class = "btn-primary"))
  })
  observeEvent(input$to_plot, nav_select("screen", "plot"))

  # Plot ----------------------------------------------------------------------------------------------------------------

  sced_plot_now <- reactive({
    options <- list(data(), stepped_phase_change = input$stepped)
    if (input$level != "model") {
      options$level <- input$level
      options$show_MAD_interval <- input$level == "median" && input$spread
    } else if (!is.null(model_problem(data()))) {
      options$level <- "mean"
    } else if (is.null(input$time) || is.null(model()$value)) {
      options$level <- "none"
    } else {
      options$model <- model()$value
    }
    collect(do.call(sced::sced_plot, options))$value + ggplot2::labs(x = input$x_label, y = input$y_label)
  })

  output$plot_notes <- renderUI(if (input$level == "model") model_note())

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
    } else if (is.null(input$time)) {
      note("To see the results of the model, answer the question about your study ", tags$a("on the data screen",
           href = "#", onclick = "Shiny.setInputValue('to_question', Math.random()); return false;", .noWS = "after"), ".")
    } else if (!is.null(model()$error)) {
      note(model()$error, type = "danger")
    }
  })
  observeEvent(input$to_question, nav_select("screen", "data"))

  output$time_help <- renderUI({
    question <- time_question(req(loaded()$value))
    if (is.null(model_problem(loaded()$value)) && !is.null(question$help)) note(question$help, type = "warning")
  })

  # there is nothing to ask if the model cannot be used, or before there is data
  output$can_model <- reactive(!is.null(loaded()$value) && is.null(model_problem(loaded()$value)))
  outputOptions(output, "can_model", suspendWhenHidden = FALSE)

  # fitted once, for both the text and the plot
  model <- reactive({
    # an answer to the question about the previous data can still be here for a moment
    req(input$time %in% time_question(data())$choices)
    collect(sced::sced_multilevel(data(), time = input$time))
  })

  output$result <- renderUI({
    if (!is.null(model_note())) return(model_note())
    text <- describe_effect(model()$value$effect, input$time)
    tagList(
      if (input$time == "none") {
        note("Not adjusted for time. Anything that changes everyone's scores, such as natural recovery, is counted as part",
             " of this change.", type = "warning")
      },
      card(card_body(
        p(strong(text[1])),
        lapply(text[-1], p),
        p("This does not by itself show that the intervention caused the change. See", misuses, "of these designs."),
        renderTable(show_table(mean_change_table(model()$value$effect), model()$value$effect$se)),
        renderTable(show_table(standardized_table(model()$value$standardized))),
        p(class = "text-muted small", "The standardized change is the mean change divided by the standard deviation between",
          "single scores of different people. It is the counterpart of Cohen's d in a group study."),
        tags$details(tags$summary("How much participants varied"),
                     renderTable(show_table(variation_table(model()$value$variation)), striped = TRUE))
      ))
    )
  })

  brinley <- reactive({
    important <- input$important
    important <- if (isTRUE(is.finite(important))) important
    validate(need(is.null(important) || important > 0, "The smallest change that matters must be above zero."))

    options <- list(data = data(), show_data = input$scores, label = input$labels, important_change = important,
                    improvement = if (input$improvement != "unset") input$improvement)
    can_model <- is.null(model_problem(data()))
    if (!can_model) options$pooled <- "none"
    if (input$baseline) {
      options$compare <- "baseline"
    } else if (can_model) {
      validate(need(input$time, ""))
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
    tagList(if (input$baseline) h5("Were scores already changing during the baseline?"), lapply(brinley()$notes, note))
  })
  output$brinley <- renderPlot(brinley()$value, res = 96, alt = paste(
    "Modified Brinley plot. Each point is a participant, and points on the diagonal did not change"))

  # Each person ---------------------------------------------------------------------------------------------------------

  output$person_change <- renderUI({
    if (!is.null(model_note())) return(model_note())
    table <- person_change_table(model()$value$participants)
    tagList(
      p(paste0("Positive changes mean that scores were higher in B than in A. From the same multilevel model as the mean",
               " change, ", describe_adjustment(input$time), ".")),
      renderTable(show_table(table, model()$value$effect$se), striped = TRUE),
      p(class = "text-muted", "The standardized change is the change divided by the standard deviation of one person's scores.",
        "The one on the mean change screen is divided by the standard deviation between people, so do not compare the two."),
      if (anyNA(table$Change)) note("Changes without a number cannot be separated from time in this design.")
    )
  })

  effect_sizes <- reactive(collect(sced::sced_analysis(data())))
  output$effect_sizes <- renderUI({
    result <- effect_sizes()
    if (!is.null(result$error)) return(note(result$error, type = "danger"))
    tagList(renderTable(show_table(effect_size_table(result$value)), striped = TRUE), lapply(result$notes, note))
  })

  # Downloads of the results --------------------------------------------------------------------------------------------

  tables <- reactive({
    fit <- if (is.null(model_problem(data())) && !is.null(input$time)) model()$value
    result <- list(
      `Mean change` = if (!is.null(fit)) mean_change_table(fit$effect),
      Standardized = if (!is.null(fit)) standardized_table(fit$standardized),
      `Each person` = if (!is.null(fit)) person_change_table(fit$participants),
      `Effect sizes` = if (!is.null(effect_sizes()$value)) effect_size_table(effect_sizes()$value),
      Variation = if (!is.null(fit)) variation_table(fit$variation),
      About = about_table(loaded()$source, if (!is.null(fit)) input$time))
    result[!vapply(result, is.null, logical(1))]
  })
  output$save_tables <- output$save_tables_too <- downloadHandler("sced_results.xlsx", function(file) {
    writexl::write_xlsx(tables(), file)
  })

  output$save_brinley <- downloadHandler("brinley_plot.png", function(file) {
    ggplot2::ggsave(file, brinley()$value, device = "png", width = 6, height = 6.3, dpi = 300)
  })
}

shinyApp(ui, server)
