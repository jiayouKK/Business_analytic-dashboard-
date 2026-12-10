#Week 10: Shiny Dashboard

library(shiny)
library(ggplot2)
library(rsconnect)
library(dplyr)
library(agridat)

Barley<-as.data.frame(beaven.barley)

ui <- fluidPage(
  # Application title
  titlePanel("Barley Yield"),
  sidebarLayout(
    position="right",
    sidebarPanel(h3("Inputs for histogram"),
                 selectInput("gen", "1. Select genotype",
                             choices=c("A"="a","B"="b","C"="c","D"="d","E"="e","F"="f","G"="g","H"="h"),selected = "a"),
                 br(),
                 selectInput("col", "2. Select histogram colour",
                             choices=c("blue","green","red","purple","grey"),selected="grey"),
                 br(),
                 sliderInput("bin","3. Select number of histogram bins",
                             min = 1, max = 25, value =c(10)),
                 br(),
                 textInput("text","4. Enter some text to be displayed","")  
    ),
    mainPanel(plotOutput("myhist"),
              tableOutput("mytable"),
              textOutput("mytext"),
              tags$div(style="colour:red",
                       tags$p("Visit us at:"),
                       tags$a(href="https://ourcodingclub.github.io","Coding club"))
    )))

server<-function(input, output) {
  
  output$myhist <- renderPlot(ggplot(Barley,aes(x=yield)) +
                              geom_histogram(bins=input$bin,
                                             fill=input$col,
                                             group=input$gen,
                                             data=Barley[Barley$gen==input$gen,],
                                             colour="black")
  )
  output$mytext<-renderText(input$text)
  output$mytable<-renderTable(Barley%>%
                                filter(gen==input$gen)%>%
                                summarise("Mean"=mean(yield),
                                          "Median"=median(yield),
                                          "STDEV"=sd(yield),
                                          "Min"=min(yield),
                                          "Max"=max(yield)))
}

tags$div(style="colour:red",
         tags$p("Visit us at:"),
         tags$a(href="https://ourcodingclub.github.io","Coding club"))

shinyApp(ui=ui,server=server)
