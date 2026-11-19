#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# regression model
model <- lm(waiting ~ eruptions, data = faithful)

# Define UI for application that draws a histogram
ui <- fluidPage(
  titlePanel("Old Faithful Geyser Data - Prediction Model"),
  sidebarLayout(
    sidebarPanel(
      # Replaces the k-means slider from the previous checkpoint.
      numericInput("eruption", "Eruption duration (minutes):",
                   value = 3.5, min = 0, step = 0.1),
      helpText("Enter an eruption duration to predict the waiting time until the next eruption.")
    ),
    mainPanel(
      h3("Predicted Waiting Time"),
      textOutput("prediction"),
      plotOutput("regressionPlot")
    )
  )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  predicted_waiting <- reactive({
    req(input$eruption)
    validate(need(is.finite(input$eruption) && input$eruption > 0,
                  "Enter a positive eruption duration."))
    predict(model, newdata = data.frame(eruptions = input$eruption))[[1]]
  })
  
  output$prediction <- renderText({
    sprintf("%.1f minutes", predicted_waiting())
  })
  
  output$regressionPlot <- renderPlot({
    prediction <- predicted_waiting()
    plot(faithful$eruptions, faithful$waiting,
         xlab = "Eruption duration (minutes)",
         ylab = "Waiting time (minutes)",
         main = "Linear Regression: Old Faithful",
         pch = 19, col = "gray50",
         xlim = range(c(faithful$eruptions, input$eruption)),
         ylim = range(c(faithful$waiting, prediction)))
    abline(model, col = "blue", lwd = 2)
    points(input$eruption, prediction, col = "red", pch = 19, cex = 1.5)
    legend("topleft", legend = c("Regression line", "Your prediction"),
           col = c("blue", "red"), lty = c(1, NA), pch = c(NA, 19), bty = "n")
  })
    
}

# Run the application 
shinyApp(ui = ui, server = server)
