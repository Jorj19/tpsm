library(shiny)

ui <- fluidPage(
  h1("Proiect Shiny funcționează!")
)

server <- function(input, output) {}

shinyApp(ui, server)