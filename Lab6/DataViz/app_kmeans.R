#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# Define UI for application that draws a kmeans clustering graph
ui <- fluidPage(

    # Application title
    titlePanel("Old Faithful Geyser Data"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            sliderInput("k", "Number of clusters (k):",
            min = 1,
            max = 10,
            value = 5,
            step = 1)
        ),

        # Show a plot of the generated distribution
        mainPanel(
          fluidPage(
            column(width = 6, plotOutput("KMeanPlot")),
          )
        )
    )
)

# Define server logic required to draw kmeans clusters
server <- function(input, output) {

    output$KMeanPlot <- renderPlot({
      set.seed(123)
      clusters <- kmeans(faithful[, c("eruptions", "waiting")], centers = input$k)
      
      plot(faithful$eruptions, faithful$waiting,
           col = clusters$cluster,
           pch = 19,
           xlab = "Eruption duration (minutes)",
           ylab = "Waiting time (minutes)",
           main = "K-Means Clustering")
    })
    
}

# Run the application 
shinyApp(ui = ui, server = server)
