#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#




# Lab Part 6: Interactive Steam Store Games visualization
# Model 2: Median playtime and positive-review percentage
library(shiny)

# Run this app from the Steam project root, which contains data/steam.csv.
data_path <- "data/steam.csv"
if (!file.exists(data_path)) {
  stop("Cannot find data/steam.csv. Run this app from the Steam project folder.")
}
steam <- read.csv(data_path, stringsAsFactors = FALSE)
required <- c("median_playtime", "positive_ratings", "negative_ratings")
if (!all(required %in% names(steam))) {
  stop("steam.csv must contain: ", paste(required, collapse = ", "))
}
steam$total_reviews <- steam$positive_ratings + steam$negative_ratings
steam$positive_pct <- ifelse(steam$total_reviews > 0,
                             100 * steam$positive_ratings / steam$total_reviews, NA_real_)

# Define UI for application that draws a histogram
ui <- fluidPage(
  titlePanel("Steam Store Games: Playtime and Positive Reviews"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("min_reviews", "Minimum number of reviews:",
                  min = 50, max = 500, value = 50, step = 25),
      helpText("Only games with 1–1,000 minutes of recorded median playtime are shown."),
      helpText("Change the review threshold to update the plot and regression model.")
    ),
    mainPanel(
      h3("Median Playtime vs. Positive Review Percentage"),
      plotOutput("steamPlot", height = "440px"),
      textOutput("summary")
    )
  )
)

# Define server logic required to draw kmeans clusters
server <- function(input, output, session) {
  filtered <- reactive({
    subset(steam, is.finite(median_playtime) & median_playtime >= 1 &
             median_playtime <= 1000 & is.finite(positive_pct) &
             total_reviews >= input$min_reviews)
  })
  
  # Model 2: single-predictor linear regression on eligible games.
  fit <- reactive({
    data <- filtered()
    validate(need(nrow(data) >= 2 && length(unique(data$median_playtime)) >= 2,
                  "Not enough games to fit a regression line."))
    lm(positive_pct ~ median_playtime, data = data)
  })
  
  output$steamPlot <- renderPlot({
    data <- filtered()
    model <- fit()
    
    # Plotting the model
    plot(data$median_playtime, data$positive_pct,
         xlab = "Median playtime (minutes)",
         ylab = "Positive reviews (%)",
         main = "Steam Games: Playtime vs. Positive Reviews",
         pch = 19, cex = 0.5, col = rgb(0.15, 0.35, 0.65, 0.3),
         xlim = c(0, 1000), ylim = c(0, 100))
    abline(model, col = "firebrick", lwd = 3)
    legend("bottomright", legend = "Fitted regression line",
           col = "firebrick", lwd = 3, bty = "n")
  })
  
  output$summary <- renderText({
    data <- filtered()
    model <- fit()
    sprintf("Games shown: %s | Regression slope: %.4f percentage points per minute",
            format(nrow(data), big.mark = ","), unname(coef(model)[2]))
  })
}

# Run the application
shinyApp(ui = ui, server = server)
