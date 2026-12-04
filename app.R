library(shiny)

source("R/data.R")
model_files <- sort(list.files("R/models", pattern = "[.]R$", full.names = TRUE))
for (path in model_files) source(path, local = TRUE)

fit_models <- list(
  fit_price_from_owners,
  fit_ratings_from_playtime,
  fit_ratings_from_platform,
  fit_ratings_from_year,
  fit_playtime_from_achievements
)

model_choices <- c(
  "Price by owners" = 1,
  "Playtime & positive reviews" = 2,
  "Platform support" = 3,
  "Release year" = 4,
  "Achievements & playtime" = 5
)

questions <- c(
  "Does a game's estimated ownership bracket help predict its price?",
  "Does median playtime help predict the percentage of positive reviews?",
  "Does support for multiple platforms help predict positive-review percentage?",
  "Does release year help predict positive-review percentage?",
  "Does achievement count help predict median playtime?"
)

units <- c("GBP", "percentage points", "percentage points", "percentage points", "minutes")

steam <- load_steam()
initial_fits <- lapply(fit_models, function(fit) fit(steam))

ui <- fluidPage(
  titlePanel("Data Exploration of Steam Store Games"),
  sidebarLayout(
    sidebarPanel(
      selectInput("model_idx", "Choose a model:", choices = model_choices),
      actionButton("refit", "Refit models"),
      textOutput("status"),
      hr(),
      helpText(sprintf("Dataset: %s titles from a May 2019 Steam snapshot.",
                       format(nrow(steam), big.mark = ","))),
      helpText("Each model compares linear regression against a training-mean baseline using held-out test MSE (lower is better).")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Selected model",
          br(),
          h4(textOutput("question")),
          plotOutput("model_plot", height = "420px"),
          verbatimTextOutput("metrics"),
          h4("Coefficients"),
          tableOutput("coefs")
        ),
        tabPanel(
          "All models",
          br(),
          h4("Test MSE comparison"),
          tableOutput("comparison")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  fits <- reactiveVal(initial_fits)
  status_text <- reactiveVal("Using initial fits.")
  
  observeEvent(input$refit, {
    elapsed <- system.time({
      fits(lapply(fit_models, function(fit) fit(steam)))
    })[["elapsed"]]
    status_text(sprintf("Refitted all models in %.2fs.", elapsed))
  })
  
  output$status <- renderText(status_text())
  
  current_idx <- reactive(as.integer(req(input$model_idx)))
  current_fit <- reactive(fits()[[current_idx()]])
  
  output$question <- renderText(questions[current_idx()])
  
  output$model_plot <- renderPlot({
    current_fit()$draw()
  })
  
  output$metrics <- renderText({
    x <- current_fit()
    u <- units[current_idx()]
    pct_change <- 100 * (1 - x$mse / x$baseline_mse)
    sprintf(
      "Test MSE: %.2f (%s^2) | Baseline MSE: %.2f | RMSE: %.2f %s | MSE change: %.1f%% | Train/Test: %s / %s",
      x$mse, u, x$baseline_mse, sqrt(x$mse), u, pct_change,
      format(x$train, big.mark = ","), format(x$test, big.mark = ",")
    )
  })
  
  output$coefs <- renderTable({
    b <- coef(current_fit()$fit)
    data.frame(Term = names(b), Estimate = unname(b), check.names = FALSE)
  }, digits = 4, striped = TRUE)
  
  output$comparison <- renderTable({
    all_fits <- fits()
    data.frame(
      Model = names(model_choices),
      Unit = units,
      `Test rows` = vapply(all_fits, function(x) x$test, integer(1)),
      `Test MSE` = vapply(all_fits, function(x) x$mse, numeric(1)),
      `Baseline MSE` = vapply(all_fits, function(x) x$baseline_mse, numeric(1)),
      `MSE reduction (%)` = vapply(all_fits, function(x) 100 * (1 - x$mse / x$baseline_mse), numeric(1)),
      check.names = FALSE
    )
  }, digits = 2, striped = TRUE, width = "100%")
}

shinyApp(ui = ui, server = server)