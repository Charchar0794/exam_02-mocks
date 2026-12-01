library(shiny)
library(tidyverse)
d <- read_csv("weather.csv",show_col_types=FALSE)
ui <- fluidPage(titlePanel("Weather explorer"),
  selectInput("station","Station",c("Choose..."="",sort(unique(d$station)))),
  textOutput("mean_temp"),plotOutput("scatter"))
server <- function(input,output) {
  selected <- reactive({req(input$station); d |> filter(station==input$station)})
  output$mean_temp <- renderText(paste("Mean temperature:",mean(selected()$temperature)))
  output$scatter <- renderPlot({
    ggplot(selected(),aes(temperature,rainfall))+geom_point()+
      coord_cartesian(xlim=range(d$temperature),ylim=range(d$rainfall))+
      labs(x="Temperature",y="Rainfall")
  })
}
shinyApp(ui,server)
