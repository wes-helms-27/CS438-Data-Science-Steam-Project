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
      actionButton("refit", "Refit models"),
      textOutput("status"),
      hr(),
      helpText(sprintf(
        "Dataset: %s titles from a May 2019 Steam snapshot.",
        format(nrow(steam), big.mark = ",")
      )),
      helpText(
        "Each model compares linear regression against a training-mean baseline using held-out test MSE (lower is better)."
      )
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
  # Safely read input$min_reviews even while hidden or before initialization.
  get_min_reviews <- function() {
    val <- input$min_reviews
    if (is.null(val) || is.na(val)) 50 else as.numeric(val)
  }
  
  # Fit Model 2 using min_reviews if supported; otherwise filter total_reviews
  # directly before calling fit_ratings_from_playtime().
  fit_playtime_model <- function(data, min_rev) {
    message(sprintf("[Model 2] Fitting with min_reviews = %s", min_rev))
    if ("min_reviews" %in% names(formals(fit_ratings_from_playtime))) {
      fit_ratings_from_playtime(data, min_reviews = min_rev)
    } else {
      tot <- if ("total_reviews" %in% names(data)) {
        data$total_reviews
      } else if (all(c("positive_ratings", "negative_ratings") %in% names(data))) {
        data$positive_ratings + data$negative_ratings
      } else {
        rep(Inf, nrow(data))
      }
      filtered <- data[!is.na(tot) & tot >= min_rev, , drop = FALSE]
      fit_ratings_from_playtime(filtered)
    }
  }
  
  run_single_model <- function(i, min_rev = get_min_reviews()) {
    if (i == 2L) {
      fit_playtime_model(steam, min_rev)
    } else {
      fit_models[[i]](steam)
    }
  }
  
  fits <- reactiveVal(initial_fits)
  status_text <- reactiveVal("Using initial fits.")
  
  observeEvent(input$refit, {
    min_rev <- get_min_reviews()
    elapsed <- system.time({
      refreshed <- lapply(seq_along(fit_models), function(i) {
        run_single_model(i, min_rev = min_rev)
      })
      fits(refreshed)
    })[["elapsed"]]
    status_text(sprintf("Refitted all models in %.2fs.", elapsed))
  })
  
  output$status <- renderText(status_text())
  
  current_idx <- reactive(as.integer(req(input$model_idx)))
  
  current_fit <- reactive({
    i <- current_idx()
    if (i == 2L) {
      run_single_model(2L, min_rev = get_min_reviews())
    } else {
      fits()[[i]]
    }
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
      "Test MSE: %.2f (%s^2) | Baseline MSE: %.2f | RMSE: %.2f %s | MSE change: %.1f%% | Train/Test: %s / %s",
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