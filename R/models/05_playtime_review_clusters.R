# Model 5: playtime and review clusters.

kmeans_ui <- function() {
  sidebarLayout(
    sidebarPanel(
      sliderInput("k", "Number of clusters:",
                  min = 2, max = 6, value = 3, step = 1),
      sliderInput("min_owners", "Minimum estimated owners:",
                  min = 0, max = 200000, value = 0, step = 20000),
      helpText("The owner filter uses the lower end of each ownership range. Changing it refits the clusters."),
      helpText("Each color groups games with similar playtime and reviews. Colors are labels, not rankings.")
    ),
    mainPanel(
      plotOutput("KMeanPlot", height = "440px"),
      h4("Games in each cluster"),
      verbatimTextOutput("cluster_counts"),
      h4("Five most common genres in each cluster"),
      verbatimTextOutput("cluster_genres"),
      helpText("Genre counts describe the groups after clustering. A game can have several genres, so genre counts overlap."),
      helpText("Only games with 1-1,000 minutes of recorded median playtime and at least 50 reviews are included. Games with zero recorded playtime are excluded.")
    )
  )
}

kmeans_server <- function(input, output, session, steam) {
  steam$total_reviews <- steam$positive_ratings + steam$negative_ratings
  steam$positive_percent <- 100 * steam$positive_ratings / steam$total_reviews
  steam$owner_min <- as.numeric(sub("-.*", "", steam$owners))

  # Keep 1-1,000 playtime minutes and 50+ reviews.
  games <- steam[steam$median_playtime > 0 & steam$median_playtime <= 1000 &
                   steam$total_reviews >= 50, ]

  # Filter games using the slider.
  filtered <- reactive({
    games[games$owner_min >= input$min_owners, ]
  })

  clusters <- reactive({
    data <- filtered()
    # Cluster scaled data (Lab 5).
    x <- scale(data[, c("median_playtime", "positive_percent")])
    set.seed(5)
    kmeans(x, centers = input$k, nstart = 20)
  })

  output$KMeanPlot <- renderPlot({
    data <- filtered()
    km.out <- clusters()

    # Color games by cluster.
    plot(data$median_playtime, data$positive_percent,
         col = km.out$cluster, pch = 20, cex = 0.5,
         xlim = c(0, 1000), ylim = c(0, 100),
         xlab = "Median playtime (minutes)", ylab = "Positive reviews (%)",
         main = "Steam games grouped by playtime and reviews")
    legend("bottomright", legend = paste("Cluster", 1:input$k),
           col = 1:input$k, pch = 20, bty = "n")
  })

  output$cluster_counts <- renderPrint({
    table(Cluster = clusters()$cluster)
  })

  output$cluster_genres <- renderPrint({
    data <- filtered()
    group <- clusters()$cluster
    for (i in 1:input$k) {
      cat("\nCluster", i, "\n")
      # Split genre lists
      genres <- unlist(strsplit(data$genres[group == i], ";"))
      counts <- sort(table(genres), decreasing = TRUE)
      print(head(counts, 5))
    }
  })
}
