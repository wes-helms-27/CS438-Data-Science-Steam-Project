library(shiny)

# ---- Data and model setup --------------------------------------------------

project_title <- "Data Exploration of Steam Store Games"

# Load the data helper and five model functions from the project folder.
# The numbered filenames sort in the same order as the model selector.
source("R/data.R")
model_files <- sort(list.files("R/models", pattern = "[.]R$", full.names = TRUE))
for (path in model_files) source(path, local = TRUE)

# Read each complete UTF-8 script for the code panel. Reading by byte count
# keeps comments, indentation, blank lines, and the final newline intact.
model_sources <- lapply(model_files, function(path) {
  code <- readChar(path, nchars = file.size(path), useBytes = TRUE)
  Encoding(code) <- "UTF-8"
  code
})

# Keep these functions and the model labels, questions, notes, and units
# below in the same order so a single selection indexes the correct model.
fit_models <- list(fit_price_from_owners, fit_ratings_from_playtime,
                   fit_ratings_from_platform, fit_ratings_from_year,
                   fit_playtime_from_achievements)
short_names <- c("Price", "Playtime & ratings", "Platforms", "Release year", "Achievements")
questions <- c(
  "Does a game's estimated ownership bracket help predict its price?",
  "Does median playtime help predict the percentage of positive reviews?",
  "Does support for multiple platforms help predict positive-review percentage?",
  "Does release year help predict positive-review percentage?",
  "Does achievement count help predict median playtime?"
)
methods <- c(
  "Ownership is a category. Linear regression estimates a separate average price for each of the four selected brackets.",
  "Playtime is numeric. A straight line estimates the change in positive-review percentage per additional minute.",
  "Platform support is a category. Linear regression estimates a separate mean for Windows-only and multi-platform titles.",
  "Release year is numeric. A straight line estimates the average change in positive-review percentage per year since 2014.",
  "Achievement count is numeric. A straight line estimates the change in median playtime per additional achievement."
)
plot_notes <- c(
  "Boxes show actual held-out prices by ownership bracket. The line inside each box is the median. Orange dots are bracket-level predictions, and the dashed line is the overall training-mean baseline. Prices beyond the whiskers are hidden here and still count toward test MSE.",
  "Dots show all eligible titles, and the line was fitted on training titles. The metrics use held-out titles.",
  "Boxes summarize held-out residuals. Zero marks a perfect prediction. Outlier markers are hidden in the plot and included in the MSE.",
  "Each column is a release year. The line was fitted on training titles. The 2019 snapshot captures only part of that release year.",
  "Dots show all eligible titles, and the line was fitted on training titles. The sample covers recorded median playtimes of 1–1,000 minutes and at most 100 achievements."
)
units <- c("GBP", "percentage points", "percentage points", "percentage points", "minutes")
# Format display values without changing the values used in calculations.
# Relative MSE reduction is positive when the fit improves on its baseline.
pretty_num <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")
percent_lower <- function(x) 100 * (1 - x$mse / x$baseline_mse)

# Load the shared data and compute the initial fits once at app startup.
# Each browser session starts with these results and can refit on demand.
steam <- load_steam()
initial_results <- lapply(fit_models, function(fit) fit(steam))

# ---- Dashboard layout -----------------------------------------------------
# navbarPage creates the top navigation. Each tabPanel defines one page.
# Static text is built here, and output placeholders are filled by server().
ui <- navbarPage(
  title = project_title, id = "page", windowTitle = project_title,
  # Shared styles for the page layout, navigation, and output cards.
  header = tags$style(HTML("
    body {background:#f2f6fa;color:#14283f;font-size:16px}
    .navbar-default {background:#10263d;border:0;border-radius:0}
    .navbar-default .navbar-brand,.navbar-default .navbar-nav>li>a {color:#eef6ff}
    .navbar-default .navbar-nav>li>a:hover,.navbar-default .navbar-brand:hover {color:#fff;background:#264764}
    .navbar-default .navbar-nav>.active>a,.navbar-default .navbar-nav>.active>a:hover {background:#28637e;color:#fff}
    .tab-content {max-width:1150px;margin:auto;padding:8px 12px 24px}
    /* Model tabs form a secondary header inside the Models page. */
    .model-navigation .nav-tabs {display:flex;flex-wrap:wrap;border-bottom:1px solid #a7bfce}
    .model-navigation .nav-tabs>li {float:none}
    .model-navigation .nav-tabs>li>a {color:#24536b;font-weight:650}
    .model-navigation .nav-tabs>li.active>a {color:#14283f;background:#e8f2f8;border-bottom-color:#e8f2f8}
    .model-navigation .tab-content {display:none}
    .model-source pre {white-space:pre;overflow:auto;max-height:32rem}
    .card {background:#fff;border:1px solid #d7e1eb;border-radius:12px;padding:20px 24px;margin:14px 0}
    .eyebrow {color:#24617b;font-weight:bold;letter-spacing:.13em;font-size:.8em}
    h1,h2,h3 {font-weight:650}
    .metrics {display:flex;flex-wrap:wrap;gap:12px;margin:14px 0}
    .metric {background:#e8f2f8;border-radius:9px;padding:12px 16px;flex:1;min-width:160px}
    .metric strong {font-size:1.45em;display:block}
    pre {background:#edf3f8;font-size:14px}
    details {margin-top:14px}
    summary {cursor:pointer;font-weight:bold;color:#24536b;margin-bottom:8px}
    .btn-primary {background:#24617b;border-color:#24617b}
    .shiny-plot-output img {max-width:100%}
  ")),
  # Overview page: project introduction, live refit control, and data summary.
  tabPanel("Overview", value = "overview",
    div(class = "card",
      div(class = "eyebrow", "PROJECT MODEL DEMO"),
      h1(project_title),
      p("What predicts price, reviews, and playtime on Steam?"),
      p("De’Ante Agleham · Wes Helms · Dylan Sprigg"),
      p("We turned five exploratory plots into single-predictor linear regressions, then tested whether each predictor improves on guessing the training-set average."),
      actionButton("refit", "Run all five models", class = "btn-primary"),
      textOutput("run_status", inline = TRUE)
    ),
    div(class = "card",
      h3("Dataset and evaluation"),
      p(sprintf("%s titles in steam.csv. One row per title, drawn from a May 2019 snapshot of Steam Store and SteamSpy data.",
                format(nrow(steam), big.mark = ","))),
      p("Fields used include price in GBP, estimated owner brackets, platforms, release dates, achievements, review counts, and recorded median playtime in minutes."),
      p("We calculate positive-review percentage from positive and total reviews, and extract release year from the date. Filters vary by model."),
      p("After filtering, each model uses a seeded train/test split of about 50/50. We score the model and the training-mean baseline on the same held-out rows using mean squared error (MSE). Lower is better."),
      tags$a("Steam Store Games dataset · Nik Davis", href = "https://www.kaggle.com/datasets/nikdavis/steam-store-games", target = "_blank")
    )
  ),
  # Models page: the tab header selects which fit to display in the shared
  # question, metrics, plot, and source panels below it.
  tabPanel("Models", value = "models",
    div(class = "card",
      # Each tab sends its model number to input$model. The tabs themselves
      # are empty because the selected model uses the shared outputs below.
      div(class = "model-navigation",
        do.call(tabsetPanel, c(
          list(id = "model", selected = "1"),
          lapply(seq_along(short_names), function(i) {
            tabPanel(paste(i, short_names[i], sep = ". "), value = as.character(i))
          })
        ))
      ),
      uiOutput("model_header"),
      uiOutput("model_metrics"),
      plotOutput("model_plot", height = "430px"),
      textOutput("plot_note"),
      tags$details(tags$summary("Show fitted coefficients"),
                   tableOutput("model_coefficients")),
      # A collapsible panel keeps the full source available below the plot.
      tags$details(class = "model-source",
                   tags$summary("Show model-building code"),
                   uiOutput("model_code"))
    )
  ),
  # Comparison page: test errors for all five fits and audience prompts.
  tabPanel("Compare & discuss", value = "compare",
    div(class = "card",
      h2("How much did each predictor help?"),
      p("Positive change means the model had lower test MSE than its baseline. Raw MSE values use squared outcome units and describe different sets of titles."),
      tableOutput("comparison"),
      textOutput("comparison_note"),
      p("A single historical split measures performance on held-out titles from this snapshot. These associations do not establish cause and effect or performance on new releases.")
    ),
    div(class = "card",
      h3("Class discussion"),
      tags$ul(
        tags$li("Which extra feature would you test next, and which model would it help?"),
        tags$li("Would you model free-to-play and paid games together or separately? Why?"),
        tags$li("What might change if we trained on older releases and tested on newer ones?"),
        tags$li("Would you judge price predictions by mean squared error or by mean absolute error in pounds? Which would you rather explain to a game developer?"),
        tags$li("Which plot made the result easiest to understand? What would you change in one of the other plots?")
      )
    ),
    conditionalPanel(
      condition = "input.model == '2'",
      sliderInput("min_reviews", "Minimum number of reviews:",
                  min = 50, max = 500, value = 50, step = 25),
      helpText("Only games with 1–1,000 minutes of recorded median playtime are shown."),
      helpText("Change the review threshold to update the plot and regression model.")
    )
  )
)

# ---- Server logic ---------------------------------------------------------
# input contains browser controls. output defines what Shiny displays in
# the matching UI placeholders. This function runs once per browser session.
server <- function(input, output, session) {
  # Store fits and the status message separately for each browser session.
  # Reactive outputs refresh automatically when these values change.
  results <- reactiveVal(initial_results)
  run_message <- reactiveVal(" Ready with results computed at startup.")

  # Run the same five functions on a button click. Time the full fit and
  # replace the displayed results after all five have finished.
  observeEvent(input$refit, {
    elapsed <- system.time({
      refreshed <- lapply(fit_models, function(fit) fit(steam))
    })[["elapsed"]]
    results(refreshed)
    run_message(sprintf(" All five fits completed in %.2f seconds.", elapsed))
  })
  output$run_status <- renderText(run_message())

  # The model tabs send a string index. Wait for a selection, convert it
  # to an integer, and reuse that index for results and presentation text.
  selected <- reactive(as.integer(req(input$model)))
  model <- reactive(results()[[selected()]])
  # Show the question and method for the active tab.
  output$model_header <- renderUI({
    i <- selected()
    tagList(h2(questions[i]), p(methods[i]))
  })
  # Use the selected model’s outcome unit for MSE and RMSE. The square root
  # of MSE puts the displayed error back in the outcome’s original unit.
  output$model_metrics <- renderUI({
    x <- model()
    unit <- units[selected()]
    metric <- function(value, label) div(class = "metric", strong(value), span(label))
    div(class = "metrics",
        metric(pretty_num(x$mse), paste0("Test MSE (", unit, "²)")),
        metric(pretty_num(x$baseline_mse), "Baseline MSE (same units)"),
        metric(paste0(pretty_num(sqrt(x$mse)), " ", unit), "Test RMSE"),
        metric(format(x$test, big.mark = ","), paste("Test titles ·", format(x$train, big.mark = ","), "training")))
  })
  # Read the estimates from the same fitted lm object used for the plot.
  # The error cards and comparison table use the errors returned by the
  # model functions, so the values update together after a refit.
  output$model_coefficients <- renderTable({
    estimates <- coef(model()$fit)
    data.frame(Term = names(estimates), Estimate = unname(estimates))
  }, digits = 6, striped = TRUE)

  # Call the plot function returned by the selected model. That function
  # retains the fitted model and the data it needs for the visual.
  output$model_plot <- renderPlot(model()$draw(), res = 110, alt = reactive(plot_notes[selected()]))
  output$plot_note <- renderText(plot_notes[selected()])
  # Pass the script as text inside a preformatted code block. Shiny escapes
  # HTML characters in the source while preserving spaces and line breaks.
  output$model_code <- renderUI({
    tags$pre(tags$code(model_sources[[selected()]]))
  })
  # Build one row per model using its own held-out sample and baseline.
  # The relative reduction describes improvement within each model’s sample.
  output$comparison <- renderTable({
    fits <- results()
    data.frame(
      Model = short_names,
      `Test titles` = vapply(fits, function(x) x$test, integer(1)),
      `Outcome unit` = units,
      `Test MSE` = vapply(fits, function(x) x$mse, numeric(1)),
      `Baseline MSE` = vapply(fits, function(x) x$baseline_mse, numeric(1)),
      `MSE reduction (%)` = vapply(fits, percent_lower, numeric(1)),
      check.names = FALSE
    )
  }, striped = TRUE, digits = 2, width = "100%")
  # Find the biggest improvement over a baseline, with a separate message
  # for the case where every reduction is zero or negative.
  output$comparison_note <- renderText({
    changes <- vapply(results(), percent_lower, numeric(1))
    best <- which.max(changes)
    if (changes[best] > 0) {
      sprintf("%s has the largest relative MSE reduction on these splits (%.2f%%).",
              short_names[best], changes[best])
    } else {
      "The training-mean baseline matched or beat every fitted model on these splits."
    }
  })
}

# Hand the page layout and server logic to Shiny as the app entry point.
shinyApp(ui, server)
