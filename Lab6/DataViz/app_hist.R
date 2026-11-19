#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# Define UI for application that draws a histogram
ui <- fluidPage(

    # Application title
    titlePanel("Old Faithful Geyser Data"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            sliderInput("bins",
                        "Number of bins:",
                        min = 1,
                        max = 30,
                        value = 16)
        ),

        # Show a plot of the generated distribution
        mainPanel(
          fluidPage(
            column(width = 6, plotOutput("distPlot")),
            column(width = 6, plotOutput("distPlot2"))
          )
        )
    )
)

# Define server logic required to draw a histogram
server <- function(input, output) {

    output$distPlot <- renderPlot({
        # generate bins based on input$bins from ui.R
        x    <- faithful[, 2]
        xbins <- seq(min(x), max(x), length.out = input$bins + 1)

        # draw the histogram with the specified number of bins
        hist(x, breaks = xbins, col = 'darkgray', border = 'white',
             xlab = 'Waiting time to next eruption (in mins)',
             main = 'Histogram of waiting times')
        
    })
    
    output$distPlot2 <- renderPlot({
      # generate bins based on input$bins from ui.R
      y    <- faithful[, 1]
      ybins <- seq(min(y), max(y), length.out = input$bins + 1)
      
      # Draw other chart for checkpoint 3 of lab 6
      
      hist(y, breaks = ybins, col = 'darkgray', border = 'white',
           xlab = 'Waiting time to next eruption (in mins)',
           main = 'Histogram of waiting times')
    })
    
    
}


# Run the application 
shinyApp(ui = ui, server = server)
