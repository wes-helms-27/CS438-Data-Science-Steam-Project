library(shiny)

# Load the data helper and five model functions from the project folder.
# The numbered filenames sort in the same order as the model selector.
source("R/data.R")
model_files <- sort(list.files("R/models", pattern = "[.]R$", full.names = TRUE))
for (path in model_files) source(path, local = TRUE)

# Read the actual source so the presentation follows the code being run.
# Show filtering through baseline evaluation, leaving the longer comments
# and plotting code in the source files.
model_snippets <- lapply(model_files, function(path) {
  lines <- readLines(path, warn = FALSE)
  end <- grep("^  m[1-5]_base_mse", lines)[1]
  snippet <- lines[2:end]
  snippet <- snippet[!grepl("^[[:space:]]*#", snippet)]
  paste(sub("^  ", "", snippet), collapse = "\n")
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
  "Each vertical band is a test-set ownership bracket's fitted price. Points above zero were underpredicted.",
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

# Define the three presentation tabs. The CSS controls the appearance,
# and the output IDs connect these placeholders to the server below.
ui <- navbarPage(
  title = "Steam · CS 438", id = "page", windowTitle = "Steam model demo",
  header = tags$style(HTML("
    body {background:#f2f6fa;color:#14283f;font-size:16px}
    .navbar-default {background:#10263d;border:0;border-radius:0}
    .navbar-default .navbar-brand,.navbar-default .navbar-nav>li>a {color:#eef6ff}
    .navbar-default .navbar-nav>li>a:hover,.navbar-default .navbar-brand:hover {color:#fff;background:#264764}
    .navbar-default .navbar-nav>.active>a,.navbar-default .navbar-nav>.active>a:hover {background:#28637e;color:#fff}
    .tab-content {max-width:1150px;margin:auto;padding:8px 12px 24px}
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
  tabPanel("Overview", value = "overview",
    div(class = "card",
      div(class = "eyebrow", "PROJECT MODEL DEMO"),
      h1("What predicts price, reviews, and playtime on Steam?"),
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
      p("Each model gets its own seeded 80/20 train/test split after filtering. We score the model and the training-mean baseline on the same held-out rows using mean squared error (MSE). Lower is better."),
      tags$a("Steam Store Games dataset · Nik Davis", href = "https://www.kaggle.com/datasets/nikdavis/steam-store-games", target = "_blank")
    )
  ),
  tabPanel("Models", value = "models",
    div(class = "card",
      radioButtons("model", "Choose a model", choices = setNames(seq_along(short_names), short_names),
                   selected = 1, inline = TRUE),
      uiOutput("model_header"),
      uiOutput("model_metrics"),
      plotOutput("model_plot", height = "430px"),
      textOutput("plot_note"),
      tags$details(tags$summary("Show model-building code"),
                   verbatimTextOutput("model_code"),
                   p("Each script sets seed 438, samples 80% of eligible rows, and uses the remaining rows for testing."))
    )
  ),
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
      p("Which extra feature would you test next, and which model would it help?"),
      p("What might change if we trained on older releases and tested on newer ones?")
    )
  )
)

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

  # The radio buttons send a string index. Wait for a selection, convert it
  # to an integer, and reuse that index for results and presentation text.
  selected <- reactive(as.integer(req(input$model)))
  model <- reactive(results()[[selected()]])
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
  # Call the plot function returned by the selected model. That function
  # retains the fitted model and the data it needs for the visual.
  output$model_plot <- renderPlot(model()$draw(), res = 110, alt = reactive(plot_notes[selected()]))
  output$plot_note <- renderText(plot_notes[selected()])
  output$model_code <- renderText(model_snippets[[selected()]])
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
