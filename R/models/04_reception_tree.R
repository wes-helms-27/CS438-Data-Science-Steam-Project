# Model 4: review classification tree.

tree_ui <- function() {
  sidebarLayout(
    sidebarPanel(
      sliderInput("depth", "Maximum tree depth:",
                  min = 1, max = 5, value = 3, step = 1),
      helpText("The tree uses price, platform support, genres, and single-player/multiplayer support."),
      helpText("Only games with at least 50 reviews are included.")
    ),
    mainPanel(
      h3("Which combinations of attributes identify well-reviewed games?"),
      textOutput("accuracy"),
      plotOutput("tree_plot", height = "600px"),
      helpText("Leaves predict Below 80% or 80% or more positive reviews. Counts are training games in those two classes, in that order."),
      h4("Test predictions"),
      verbatimTextOutput("prediction_table"),
      helpText("Rows are predictions; columns are actual outcomes. The diagonal contains correct predictions."),
      helpText("A deeper tree may fit the training data better without helping test accuracy. Comparing many depths on this test set is exploratory."),
      helpText("These patterns do not prove that a feature causes better reviews.")
    )
  )
}

tree_server <- function(input, output, session, steam) {
  steam$total_reviews <- steam$positive_ratings + steam$negative_ratings

  # Keep games with 50+ reviews, including free games.
  games <- steam[steam$total_reviews >= 50 & steam$price >= 0, ]
  games$positive_percent <- 100 * games$positive_ratings / games$total_reviews
  games$reception <- factor(ifelse(games$positive_percent >= 80,
                                   "80% or more", "Below 80%"),
                            levels = c("Below 80%", "80% or more"))

  # Make yes/no genre columns.
  games$Action <- factor(ifelse(grepl("(^|;)Action($|;)", games$genres), "Yes", "No"))
  games$Adventure <- factor(ifelse(grepl("(^|;)Adventure($|;)", games$genres), "Yes", "No"))
  games$Casual <- factor(ifelse(grepl("(^|;)Casual($|;)", games$genres), "Yes", "No"))
  games$RPG <- factor(ifelse(grepl("(^|;)RPG($|;)", games$genres), "Yes", "No"))
  games$Strategy <- factor(ifelse(grepl("(^|;)Strategy($|;)", games$genres), "Yes", "No"))
  games$Simulation <- factor(ifelse(grepl("(^|;)Simulation($|;)", games$genres), "Yes", "No"))
  games$Multiplayer <- factor(ifelse(grepl("(^|;)Multi-player($|;)", games$categories), "Yes", "No"))
  games$Singleplayer <- factor(ifelse(grepl("(^|;)Single-player($|;)", games$categories), "Yes", "No"))
  games$Multiple_platforms <- factor(ifelse(grepl(";", games$platforms), "Yes", "No"))

  # Split training and test games.
  set.seed(438)
  train <- sample(1:nrow(games), nrow(games) / 2)
  test <- games[-train, ]

  # Baseline: most common training class.
  majority <- names(which.max(table(games$reception[train])))
  baseline_accuracy <- mean(test$reception == majority)

  # Share the fitted tree.
  fit <- reactive({
    # Fit the tree (Lab 4).
    rpart(reception ~ price + Multiple_platforms + Action + Adventure +
            Casual + RPG + Strategy + Simulation + Multiplayer + Singleplayer,
          data = games, subset = train, method = "class",
          control = rpart.control(maxdepth = input$depth,
                                  minsplit = 100, cp = 0.001))
  })

  output$prediction_table <- renderPrint({
    tree.pred <- predict(fit(), test, type = "class")
    table(Predicted = tree.pred, Actual = test$reception)
  })

  output$accuracy <- renderText({
    train.pred <- predict(fit(), games[train, ], type = "class")
    test.pred <- predict(fit(), test, type = "class")
    train_accuracy <- mean(train.pred == games$reception[train])
    test_accuracy <- mean(test.pred == test$reception)
    paste("Training accuracy:", round(100 * train_accuracy, 1),
          "% | Test accuracy:", round(100 * test_accuracy, 1),
          "% | Test baseline:", round(100 * baseline_accuracy, 1), "%")
  })

  output$tree_plot <- renderPlot({
    rpart.plot(fit(), type = 3, extra = 1)
  })
}
