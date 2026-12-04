library(shiny)
library(rpart)
library(rpart.plot)

source("R/data.R")
model_files <- sort(list.files("R/models", pattern = "[.]R$", full.names = TRUE))
for (path in model_files) source(path, local = TRUE)

fit_models <- list(
  fit_price_from_owners,
  fit_ratings_from_playtime,
  fit_ratings_from_platform
)

model_choices <- c(
  "Price by owners" = 1,
  "Playtime & positive reviews" = 2,
  "Platform support" = 3,
  "Review decision tree" = 4,
  "Playtime & reviews clustering" = 5
)

questions <- c(
  "Does a game's estimated ownership bracket help predict its price?",
  "Does median playtime help predict the percentage of positive reviews?",
  "Does support for multiple platforms help predict positive-review percentage?",
  "Which game attributes help predict at least 80% positive reviews?",
  "Which games have similar playtime and positive-review percentages?"
)

units <- c("GBP", "percentage points", "percentage points")

steam <- load_steam()
initial_fits <- lapply(fit_models, function(fit) fit(steam))

ui <- fluidPage(
  titlePanel("Data Exploration of Steam Store Games"),
  sidebarLayout(
    sidebarPanel(
      selectInput("model_idx", "Choose a model:", choices = model_choices),
      
      # Model 2 slider
      conditionalPanel(
        condition = "input.model_idx == '2'",
        sliderInput(
          "min_reviews",
          "Minimum number of reviews:",
          min = 50,
          max = 500,
          value = 50,
          step = 25
        ),
        helpText("Applies to Playtime & positive reviews (1–1,000 min median playtime).")
      ),
      actionButton("refit", "Refit regressions"),
      textOutput("status"),
      hr(),
      helpText(sprintf(
        "Dataset: %s titles from a May 2019 Steam snapshot.",
        format(nrow(steam), big.mark = ",")
      )),
      helpText(
        "Models 1–3 use regression and test MSE. Model 4 uses a decision tree and test accuracy. Model 5 uses k-means to group similar games."
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Selected model",
          br(),
          conditionalPanel(
            condition = "input.model_idx <= 3",
            h4(textOutput("question")),
            plotOutput("model_plot", height = "420px"),
            verbatimTextOutput("metrics"),
            h4("Coefficients"),
            tableOutput("coefs")
          ),
          conditionalPanel(
            condition = "input.model_idx == 4",
            tree_ui()
          ),
          conditionalPanel(
            condition = "input.model_idx == 5",
            kmeans_ui()
          )
        ),
        tabPanel(
          "Regression comparison",
          br(),
          h4("Test MSE comparison"),
          tableOutput("comparison"),
          helpText("The Model 2 row updates with the review slider. Different thresholds select different test games, so MSE changes do not by themselves show a better model."),
          helpText("See Model 4 for classification accuracy and its prediction table. Model 5 describes clusters and has no prediction accuracy.")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  tree_server(input, output, session, steam)
  kmeans_server(input, output, session, steam)

  # Use 50 until the slider is ready.
  get_min_reviews <- function() {
    val <- input$min_reviews
    if (is.null(val) || is.na(val)) 50 else as.numeric(val)
  }
  
  fits <- reactiveVal(initial_fits)
  status_text <- reactiveVal("Using initial fits.")

  # Keep the graph, metrics, and comparison row together.
  observeEvent(input$min_reviews, {
    refreshed <- fits()
    refreshed[[2]] <- fit_ratings_from_playtime(steam, get_min_reviews())
    fits(refreshed)
  })
  
  observeEvent(input$refit, {
    min_rev <- get_min_reviews()
    elapsed <- system.time({
      refreshed <- lapply(fit_models, function(fit) fit(steam))
      refreshed[[2]] <- fit_ratings_from_playtime(steam, min_rev)
      fits(refreshed)
    })[["elapsed"]]
    status_text(sprintf("Refitted regressions in %.2fs.", elapsed))
  })
  
  output$status <- renderText(status_text())
  
  current_idx <- reactive(as.integer(req(input$model_idx)))
  
  current_fit <- reactive({
    req(current_idx() <= 3)
    fits()[[current_idx()]]
  })
  
  output$question <- renderText(questions[current_idx()])
  
  output$model_plot <- renderPlot({
    current_fit()$draw()
  })
  
  output$metrics <- renderText({
    x <- current_fit()
    u <- units[current_idx()]
    pct_change <- 100 * (1 - x$mse / x$baseline_mse)
    extra <- if (current_idx() == 2L) {
      sprintf(" | Min reviews: %s", format(get_min_reviews(), big.mark = ","))
    } else {
      ""
    }
    sprintf(
      "Test MSE: %.2f (%s^2) | Baseline MSE: %.2f | RMSE: %.2f %s | MSE change: %.1f%% | Train/Test: %s / %s%s",
      x$mse, u, x$baseline_mse, sqrt(x$mse), u, pct_change,
      format(x$train, big.mark = ","), format(x$test, big.mark = ","), extra
    )
  })
  
  output$coefs <- renderTable({
    b <- coef(current_fit()$fit)
    data.frame(Term = names(b), Estimate = unname(b), check.names = FALSE)
  }, digits = 4, striped = TRUE)
  
  output$comparison <- renderTable({
    all_fits <- fits()
    data.frame(
      Model = names(model_choices)[1:3],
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
