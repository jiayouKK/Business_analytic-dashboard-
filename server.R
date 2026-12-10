#
# This is the server logic of a Shiny web application. You can run the
# application by clicking 'Run App' above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# Define server logic required to draw a histogram
function(input, output) {

    output$plot <- renderPlot(ggplot(Barley,aes=(x=yield)) +
                                geom_histogram(bins=7,
                                              fill="grey",
                                              data=Barley,
                                              colour="black")

    )
}

function(input, output) {
  
  output$plot <- renderPlot(ggplot(Barley,aes=(x=yield)) +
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
