library(shiny)
library(tidyverse)
d <- read_csv("activity.csv",show_col_types=FALSE)
ui <- fluidPage(titlePanel("Activity explorer"),
  selectInput("activity","Activity",c("Choose..."="",sort(unique(d$activity)))),
  numericInput("minimum","Minimum minutes",value=0,min=0),
  textOutput("count"),plotOutput("scatter"))
server <- function(input,output) {
  selected <- reactive({
    req(input$activity)
    d |> filter(activity==input$activity,minutes>=input$minimum)
  })
  output$count <- renderText(paste("Matching rows:",nrow(selected())))
  output$scatter <- renderPlot({
    x <- selected()
    validate(need(nrow(x)>0,"No matching observations"))
    ggplot(x,aes(minutes,steps))+geom_point()+
      coord_cartesian(xlim=range(d$minutes),ylim=range(d$steps))+
      labs(x="Minutes",y="Steps")
  })
}
shinyApp(ui,server)
