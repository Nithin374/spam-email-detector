# Simple test to check if app loads
library(shiny)

ui <- fluidPage(
  h1("Test App"),
  p("If you see this, Shiny is working!")
)

server <- function(input, output, session) {
  
}

shinyApp(ui = ui, server = server)
