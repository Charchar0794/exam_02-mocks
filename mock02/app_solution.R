library(shiny)
library(tidyverse)
d <- read_csv("ratings.csv",show_col_types=FALSE)
ui <- fluidPage(titlePanel("Service ratings"),
  selectInput("service","Service",c("Choose..."="",sort(unique(d$service)))),
  textOutput("summary"),plotOutput("ratings"))
server <- function(input,output) {
  selected <- reactive({req(input$service); d |> filter(service==input$service)})
  output$summary <- renderText(paste("n =",nrow(selected()),"; mean =",mean(selected()$rating)))
  output$ratings <- renderPlot({
    ggplot(selected(),aes(factor(rating,levels=1:5)))+geom_bar()+
      scale_x_discrete(drop=FALSE)+labs(x="Rating",y="Count")
  })
}
shinyApp(ui,server)
