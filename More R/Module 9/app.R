library(shiny)

ptrain <- function(y) {
  (75*y-y^3)/(500) + 0.5
}

mytrain <- function(a, b) {
  
  dtrain <- function(x) {
    ifelse(-5 < x & x < 5, (3/500)*(25 - x^2), 0)
  }
  
  xcurve <- seq(a, b, length = 500)
  ycurve <- dtrain(xcurve)
  
  prob <- ptrain(b) - ptrain(a)
  dec <- round(prob, 4)
  
  curve(dtrain(x), 
        xlim = c(a - 5, b + 5),
        col = 'blue',
        xlab = 'Y value',
        ylab = 'Density',
        main = "Time a train is late")
  axis(1, at = c(a))
  axis(1, at = c(b))
  polygon(x = c(a, xcurve, b), 
          y = c(0, ycurve, 0), 
          col = 'red')
  text(b + 3, 0.10, paste0("Area = ", dec))
  
}

ui <- fluidPage(

    titlePanel("Train Lateness"),

    sidebarLayout(
        sidebarPanel(
            sliderInput("aandb",
                        "a and b endpoints P(a<=y<=b)",
                        min = -10,
                        max = 10,
                        value = c(-3, 2),
                        step = 0.0001)
        ),

        mainPanel(
           plotOutput("plot", brush = "plot_brush", click = "plot_click"),
           verbatimTextOutput("txt")
        )
    )
)

server <- function(input, output) {
  
  observeEvent(input$plot_brush, {
    x1 <- round(input$plot_brush$xmin, 4)
    x2 <- round(input$plot_brush$xmax, 4)
    updateSliderInput(inputId = "aandb", value = c(x1, x2))
  })
    output$plot <- renderPlot({
        
      mytrain(a = input$aandb[1],
              b = input$aandb[2])
    })
    
    output$txt <- renderPrint({
      
      req(input$plot_brush)
      x1 <- round(input$plot_brush$xmin, 4)
      x2 <- round(input$plot_brush$xmax, 4)
      cat("P(", x1, " <= Y <= ", x2, ") = ", round(ptrain(x2)-ptrain(x1), 4), sep = "")
    })
}
shinyApp(ui = ui, server = server)
