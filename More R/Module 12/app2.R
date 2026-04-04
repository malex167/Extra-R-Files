library(dplyr)
library(shiny)

mypower <- function(n, delta, sigma, alpha) {
  n <- 1:n
  zb <- delta * sqrt(n)/sigma
  Power <- pnorm(zb - qnorm(1 - alpha/2, 0, 1), mean = 0, sd = 1)
  plot(Power, 
       type = "l", 
       xlab = "n", 
       main = paste0("Power Calculation: Delta = ",delta, " Sigma = ", sigma, " Alpha = ", alpha, " n = ", length(n)))
  list(power = Power[length(n)], n = length(n), delta = delta, alpha = alpha, beta = 1 - Power[length(n)])
}

ui <- fluidPage(
  
  titlePanel("Calculating Power:"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("n",
                  "Sample Length:",
                  min = 0,
                  max = 50,
                  value = 10,
                  step = 1),
      
      sliderInput("alpha", 
                  "Alpha value:",
                  min = 0,
                  max = 1,
                  value = 0.02, 
                  step = 0.01),
      
      sliderInput("delta",
                  "Delta Value:",
                  min = 0,
                  max = 25,
                  value = 2,
                  step = 1),
      
      sliderInput("sigma",
                  "Standard Deviation:",
                  min = 0,
                  max = 25,
                  value = 2,
                  step = 1)
    ),
    
    mainPanel(
      plotOutput("hist", click = "plot_click"),
      textOutput("power")
    )
  )
)

server <- function(input, output) {
  
  alpha <- reactive(input$alpha)
  n <- reactive(input$n)
  delta <- reactive(input$delta)
  sigma <- reactive(input$sigma)
  
  p <- reactive({
    mypower(alpha = alpha(),
            n = n(),
            delta = delta(),
            sigma = sigma())
  })
  
  observeEvent(input$plot_click, {
    output$power <- renderText({
      c("Power Value:", round(input$plot_click$y, 4))
    })
  })
  
  output$hist <- renderPlot({
    p()
  })
}

shinyApp(ui = ui, server = server)
