library(shiny)
library(dplyr)

diam <- spruce$BHDiameter
height <- spruce$Height

myf <- function(x,xk,coef){
  coef$coefficients[1]+coef$coefficients[2]*(x) + coef$coefficients[3]*(x-xk)*(x-xk>0)
}

myknot <- function(xk, x, y){
  
  coeff <- function(xk){
    df <- within(spruce, 
                 {
                   X <- (BHDiameter-xk)*(BHDiameter>xk)
                 }
    ) 
    lmp <- lm(Height ~ BHDiameter + X, data=df)
    list(coefficients = lmp$coefficient, residuals = lmp$residuals)
  }
  
  opmyknot <- function(xk, x, y){
    
    coeff <- function(xk){
      df <- within(spruce, 
                   {
                     X <- (BHDiameter-xk)*(BHDiameter>xk)
                   }
      ) 
      lmp <- lm(Height ~ BHDiameter + X, data=df)
      list(coefficients = lmp$coefficient, residuals = lmp$residuals)
    }
    
    cf <- coeff(xk)
    
    RSS <- sum(cf$residuals^2)
    TSS <- sum((y - mean(y))^2)
    R2 <- 1 - (RSS)/TSS
    
    R2
  }
  cf <- coeff(xk)
  
  RSS <- sum(cf$residuals^2)
  TSS <- sum((y - mean(y))^2)
  R2 <- 1 - (RSS)/TSS
  
  list(R2 = R2, cf = cf)
}

ui <- fluidPage(
  
  titlePanel("Knot Modeling"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("knot",
                  "Choose knot value:",
                  min = 5.8,
                  max = 29.8,
                  value = 17,
                  step = 0.01),
      
      sliderInput("lu", 
                  "Choose lower and upper root intervals:",
                  min = 5.8,
                  max = 29.8,
                  value = c(10, 15), 
                  step = 0.01)
    ),
    
    mainPanel(
      plotOutput("plot1", click = "plot_click"),
      plotOutput("plot2")
    )
  )
)

server <- function(input, output) {
  
  knot <- reactive(input$knot)
  lower <- reactive(input$lu[1])
  upper <- reactive(input$lu[2])
  
  maxx <- reactive(optimize(opmyknot,interval = c(lower(),upper()), x = diam, y = height, maximum = TRUE)$maximum)
  maxy <- reactive(optimize(opmyknot,interval = c(lower(),upper()), x = diam, y = height, maximum = TRUE)$objective)
  
  observeEvent(input$plot_click, {
    updateSliderInput(inputId = "knot", value = input$plot_click$x)
  })
  output$plot1 <- renderPlot({
    
    plot(spruce$BHDiameter, 
         spruce$Height,
         pch = 21, 
         cex=1.6,
         bg="green",
         main="Height ~ BHDiameter using piecewise regression",
         xlab = "BHDiameter",
         ylab = "Height")
    points(knot(), 
           max(myknot(knot(), spruce$BHDiameter, spruce$Height)$cf$coefficients[1]+
                 myknot(knot(), spruce$BHDiameter, spruce$Height)$cf$coefficients[2]*(knot()) + 
                 myknot(knot(), spruce$BHDiameter, spruce$Height)$cf$coefficients[3]*(spruce$BHDiameter-knot())*(spruce$BHDiameter-knot()>0)),
           bg = 'orange',
           pch = 21,
           cex = 2.4)
    points(maxx(),
           myknot(knot(), spruce$BHDiameter, spruce$Height)$cf$coefficients[1]+
           myknot(knot(), spruce$BHDiameter, spruce$Height)$cf$coefficients[2]*(maxx()) +
           myknot(knot(), spruce$BHDiameter, spruce$Height)$cf$coefficients[3]*(maxx()-knot())*(maxx()-knot()>0),
           bg = 'purple',
           pch = 21,
           cex = 2.4)
    text(knot(), 
         max(myknot(knot(), spruce$BHDiameter, spruce$Height)$cf$coefficients[1]+
               myknot(knot(), spruce$BHDiameter, spruce$Height)$cf$coefficients[2]*(knot()) + 
               myknot(knot(), spruce$BHDiameter, spruce$Height)$cf$coefficients[3]*(spruce$BHDiameter-knot())*(spruce$BHDiameter-knot()>0)) - 5,
         labels = paste0("R. squared = ", round(myknot(knot(), spruce$BHDiameter, spruce$Height)$R2, digits = 4)))
    curve(myf(x = x,
              xk = knot(),
              coef = myknot(xk = knot(),
                            x = spruce$BHDiameter,
                            y = spruce$Height)$cf), 
          add=TRUE, 
          lwd=2,
          col="Blue")
  })
  
  output$plot2 <- renderPlot({
    
    plot(x,y, 
         type = "l",
         lwd = 1.5,
         main = "Determination of possible knots",
         xlab = "knot",
         ylab = expression(R^2))
    abline(v = maxx(), 
           h = maxy(),
           lwd = 1)
    text(maxx() + 1.2, 0.7, round(maxx(), 4))
    text(6.2, maxy() - 0.01, round(maxy(), 5))
 })
}

shinyApp(ui = ui, server = server)
