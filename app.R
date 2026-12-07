# APPLICATION SETUP
# Shiny provides the browser UI and reactive server; rpart supplies CART
# and rpart.plot supplies the decision-tree visualization.
library(shiny)
library(rpart)
library(rpart.plot)

# Load the shared data-loading functions before sourcing model definitions.
# The sorted file list gives a deterministic source order. Each script
# registers its functions in the application environment.
source("R/data.R")
model_files <- sort(list.files("R/models", pattern = "[.]R$", full.names = TRUE))
for (path in model_files) source(path, local = TRUE)

# Store the three regression fitting functions rather than their results.
# Their order matches model_choices, questions, units, and initial_fits.
fit_models <- list(
  fit_price_from_owners,
  fit_ratings_from_playtime,
  fit_ratings_from_platform
)

# Named vector: the browser displays the names and sends the numeric IDs
# as strings. IDs 4–6 are handled by their own UI/server functions.
model_choices <- c(
  "Price by owners" = 1,
  "Playtime & positive reviews" = 2,
  "Platform support" = 3,
  "Review decision tree" = 4,
  "Playtime & reviews clustering" = 5,
  "Genre decision tree" = 6
)

# Research questions indexed by model ID. The regression panel displays
# the matching question whenever the model selector changes.
questions <- c(
  "Does a game's estimated ownership bracket help predict its price?",
  "Does median playtime help predict the percentage of positive reviews?",
  "Does support for multiple platforms help predict positive-review percentage?",
  "Which game attributes help predict at least 80% positive reviews?",
  "Which games have similar playtime and positive-review percentages?",
  "Which attributes help classify a game into one of eight gameplay genres?"
)

# Response units for the three regression models, used to label MSE
# (squared units) and RMSE (original response units).
units <- c("GBP", "percentage points", "percentage points")

# Load the dataset once when the application starts. Fit the default
# regressions before serving sessions so initial results are available.
steam <- load_steam()
initial_fits <- lapply(fit_models, function(fit) fit(steam))

# USER INTERFACE
# fluidPage uses Bootstrap’s responsive 12-column layout. The sidebar
# occupies three columns and the main content occupies nine.
ui <- fluidPage(
  # Keep the genre plot at its native resolution, even when wider than the panel.
  # These CSS rules preserve the native PNG dimensions and allow overflow
  # inside a bounded scrolling container. The checkbox selector overrides
  # image width only for the optional fit-to-panel overview.
  tags$head(tags$style(HTML("
    .genre-tree-scroll {
      width: 100%; max-height: 75vh; overflow: auto;
      border: 1px solid #ddd; border-radius: 4px;
      background: white; margin-bottom: 14px;
    }
    .genre-tree-scroll .shiny-image-output {
      width: 100% !important; height: auto !important; min-height: 45px;
    }
    .genre-tree-scroll img {
      display: block; max-width: none !important; height: auto !important;
    }
    #genre_tree_fit_view:checked ~ .genre-tree-scroll img {
      max-width: 100% !important;
    }
  "))),
  # Display the application title above the model controls and outputs.
  titlePanel("Data Exploration of Steam Store Games"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      # Model navigation is independent of the Update Model button.
      selectInput("model_idx", "Choose a model:", choices = model_choices),
      
      # One shared button commits model parameters across the dashboard.
      # The button value is a click counter observed by the server.
      actionButton("update_model", "Update Model", class = "btn-primary"),
      helpText("Adjust model settings, then click Update Model to apply them together."),
      # Display server-generated feedback about the last committed update.
      textOutput("status"),
      hr(),
      # Use the actual loaded row count instead of hard-coding dataset size.
      helpText(sprintf(
        "Dataset: %s titles from a May 2019 Steam snapshot.",
        format(nrow(steam), big.mark = ",")
      )),
      helpText(
        "Models 1–3 use regression and test MSE. Model 4 uses a decision tree and test accuracy. Model 5 uses k-means to group similar games. Model 6 predicts one of eight gameplay genres using a multiclass classification tree."
      )
    ),
    # Main content contains a model-specific view and a separate comparison
    # tab; each output ID is paired with a server renderer below.
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel(
          "Selected model",
          br(),
          # Model 2 slider
          # The JavaScript condition controls browser visibility, not whether
          # server-side expressions are automatically recalculated.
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
          # All three regressions reuse the same question, plot, metrics and
          # coefficient output IDs; current_fit selects the appropriate result.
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
            # Model 4 supplies its own controls and output placeholders.
            tree_ui()
          ),
          conditionalPanel(
            condition = "input.model_idx == 5",
            # Model 5 supplies its own clustering controls and output placeholders.
            kmeans_ui()
          ),
          conditionalPanel(
            condition = "input.model_idx == 6",
            # Model 6 supplies multiclass tree controls, image and diagnostic tables.
            genre_tree_ui()
          )
        ),
        tabPanel(
          # Compare regression error with the training-mean baseline. MSE values
          # with different response units are not directly comparable.
          "Regression comparison",
          br(),
          h4("Test MSE comparison"),
          tableOutput("comparison"),
          helpText("The Model 2 row updates when you click Update Model. Different thresholds select different test games, so MSE changes do not by themselves show a better model."),
          helpText("See Models 4 and 6 for classification accuracy and confusion matrices. Model 5 describes clusters and has no prediction accuracy.")
        ),
        tabPanel(
          "About",
          br(),
          h3("About this project"),
          h4("Our team"),
          p("De’Ante Agleham, Wes Helms, and Dylan Sprigg"),
          p("CS 438 Data Project"),
          h4("Domain context"),
          p("Steam is a digital platform where developers and publishers distribute games and players purchase, play, and review them. Its catalog provides information about game prices, genres, supported platforms, and player reception."),
          p("We use a May 2019 dataset combining Steam Store and SteamSpy information. Estimated ownership describes audience reach, recorded playtime provides an engagement measure, and positive-review percentage describes player satisfaction."),
          h4("Our purpose"),
          p("We are a video game publisher investigating which attributes are worth considering when planning our next game. We use regressions, decision trees, and clustering to examine relationships and identify groups of comparable games for further research."),
          p("These historical patterns do not prove that a feature causes success."),
          h4("Attributions"),
          tags$ul(
            tags$li(strong("Dylan Sprigg: "),
                    "Created the playtime and reviews clustering model and the review decision tree. Integrated Shiny UI and server functions into app.R, including the rpart and rpart.plot libraries. Wrote the publisher roleplay script about identifying attributes for the company's game development teams."),
            tags$li(strong("De’Ante Agleham: "),
                    "Created two regression models, added a Shiny slider, and helped identify relationships between game attributes."),
            tags$li(strong("Wes Helms: "),
                    "Designed and built most of the main dashboard, created the genre decision tree and one regression model, and added the corresponding Shiny sliders.")
          ),
          h4("Data source"),
          tags$a("Steam Store Games by Nik Davis on Kaggle",
                 href = "https://www.kaggle.com/datasets/nikdavis/steam-store-games",
                 target = "_blank", rel = "noopener noreferrer")
        )
      )
    )
  )
)

# SERVER LOGIC
# This function runs separately for each browser session. input contains
# live browser values; output connects renderers to UI placeholders.
server <- function(input, output, session) {
  # Model servers receive committed settings, not live browser controls.
  # Session-local snapshot of committed controls. Passing this object to
  # model servers isolates training from intermediate browser edits.
  applied <- reactiveValues()
  # Copy all current control values into the committed snapshot. isolate
  # prevents reads from creating unintended reactive dependencies.
  copy_settings <- function() {
    values <- isolate(reactiveValuesToList(input, all.names = TRUE))
    # Navigation and the update button are not training parameters.
    for (id in setdiff(names(values), c("model_idx", "update_model"))) {
      # Assign only changed values so unrelated reactive consumers are not
      # invalidated by an identical setting on every button click.
      if (!identical(isolate(applied[[id]]), values[[id]])) {
        applied[[id]] <- values[[id]]
      }
    }
  }

  # Initialize once when the browser has supplied its initial inputs.
  # The high-priority one-time observer captures initial browser values
  # so models can display defaults before the first manual update.
  observeEvent(input$model_idx, {
    copy_settings()
  }, once = TRUE, priority = 100)

  # Navigation is immediate; other controls remain committed until Apply.
  # Keep the selected model ID synchronized immediately. The other
  # committed inputs do not change merely because the user navigates.
  observeEvent(input$model_idx, {
    applied$model_idx <- input$model_idx
  }, priority = 90)

  # Register the specialized model servers with the committed snapshot
  # in place of raw input. All share the same dataset and session outputs.
  tree_server(applied, output, session, steam)
  kmeans_server(applied, output, session, steam)
  genre_tree_server(applied, output, session, steam)

  # Store the current regression results and applied review threshold
  # per session, leaving the global initial fits untouched.
  fits <- reactiveVal(initial_fits)
  status_text <- reactiveVal("Using initial settings.")
  last_reviews <- reactiveVal(50)

  # Handle one explicit update event. Read the live settings at click time;
  # ignoreInit prevents this handler from firing during initialization.
  observeEvent(input$update_model, {
    # Use the original threshold of 50 when the slider is unavailable.
    # Convert the value to numeric before passing it to the fitting function.
    min_rev <- input$min_reviews
    if (is.null(min_rev) || is.na(min_rev)) min_rev <- 50
    min_rev <- as.numeric(min_rev)
    # Fit the changed regression before publishing its committed settings.
    # Only refit regression Model 2 if its threshold actually changed.
    # Models 1 and 3 retain their original fitted objects.
    if (min_rev != last_reviews()) {
      refreshed <- fits()
      refreshed[[2]] <- fit_ratings_from_playtime(steam, min_rev)
      fits(refreshed)
      last_reviews(min_rev)
    }
    # Publish the remaining committed settings after the regression update.
    # Dependent model reactives can now recompute using the new snapshot.
    copy_settings()
    status_text("Settings applied. Edit controls and click Update Model again when ready.")
  }, ignoreInit = TRUE, priority = 100)

  output$status <- renderText(status_text())
  
  # Convert the selected model ID into a numeric list index. req waits
  # for the browser to supply a selection.
  current_idx <- reactive(as.integer(req(input$model_idx)))
  
  # Return a cached regression fit only for IDs 1–3. Other models use
  # their independent server renderers.
  current_fit <- reactive({
    req(current_idx() <= 3)
    fits()[[current_idx()]]
  })
  
  # Connect the current research question to its UI text placeholder.
  output$question <- renderText(questions[current_idx()])
  
  # Call the drawing function stored by the selected regression model.
  output$model_plot <- renderPlot({
    current_fit()$draw()
  })
  
  # Report held-out prediction error and sample sizes from the same fit.
  # MSE reduction = 100 × (1 − model MSE / baseline MSE); negative values
  # indicate the model performed worse than the baseline.
  output$metrics <- renderText({
    x <- current_fit()
    u <- units[current_idx()]
    pct_change <- 100 * (1 - x$mse / x$baseline_mse)
    # Show the committed threshold, not the pending browser slider value.
    extra <- if (current_idx() == 2L) {
      sprintf(" | Min reviews: %s", format(last_reviews(), big.mark = ","))
    } else {
      ""
    }
    sprintf(
      "Test MSE: %.2f (%s^2) | Baseline MSE: %.2f | RMSE: %.2f %s | MSE change: %.1f%% | Train/Test: %s / %s%s",
      x$mse, u, x$baseline_mse, sqrt(x$mse), u, pct_change,
      format(x$train, big.mark = ","), format(x$test, big.mark = ","), extra
    )
  })
  
  # Extract fitted coefficients and retain term names for interpretation.
  output$coefs <- renderTable({
    b <- coef(current_fit()$fit)
    data.frame(Term = names(b), Estimate = unname(b), check.names = FALSE)
  }, digits = 4, striped = TRUE)
  
  # Build the comparison table from cached regression results. vapply
  # requires each extractor to return one value of the specified type.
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

# APPLICATION ENTRY POINT
# Combine the UI and server definitions into the runnable Shiny app.
shinyApp(ui = ui, server = server)
