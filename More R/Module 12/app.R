library(shiny)
library(dplyr)

mylambda1 <- function(iter, alpha = 0.05) {
  y <- c(4.5052, 5.4089, 4.8848, 5.0478, 6.9697, 4.4436, 3.8956, 5.9755, 4.6879, 6.1052)
  
  logl <- function(y) {
    n <- length(y)
    -n*(mean(y)^2)/2
  }
  
  n <- length(y)
  sam <- sample(x = y, size = n*iter, replace = TRUE)
  mat <- matrix(sam, nrow = n, ncol = iter)
  
  xstat1 <- apply(X = mat, 2, FUN = "logl")
  h1 <- hist(xstat1, plot = FALSE)
  r1 <- h1$density/max(h1$density)
  
  loglambdacut <- quantile(xstat1,alpha)
  
  plt1 <- hist(xstat1, 
       freq = FALSE, 
       col = rgb(r1, r1^2, 0),
       xlab = "log(lambda)",
       main = "Distribution of log(lambda)")
  abline(v = loglambdacut, lwd = 2, col = 'blue')
  
  list(xstat1 = xstat1, sam = sam, mat = mat, loglambdacut = loglambdacut, plt1 = plt1)
}

mylambda2 <- function(iter, alpha = 0.05) {
  y <- c(4.5052, 5.4089, 4.8848, 5.0478, 6.9697, 4.4436, 3.8956, 5.9755, 4.6879, 6.1052)
  
  logl <- function(y) {
    n <- length(y)
    -n*(mean(y)^2)/2
  }
  
  n <- length(y)
  sam <- sample(x = y, size = n*iter, replace = TRUE)
  mat <- matrix(sam, nrow = n, ncol = iter)
  
  xstat2 <- apply(X = mat, 2, FUN = "mean")
  h2 <- hist(xstat2, plot = FALSE)
  r2 <- h2$density/max(h2$density)
  
  loglambdacut <- quantile(xstat1,alpha)
  ybarcut <- quantile(xstat2, 1 - alpha)
  ybarestimate <- sqrt(-2 * loglambdacut/n)
  
  plt2 <- hist(xstat2, 
               freq = FALSE, 
               col = rgb(r2, r2^2, 0),
               xlab = "Ybar",
               main = "Distribution of Ybar")
  abline(v = ybarcut, lwd = 2, col = 'blue')
  
  list(xstat2 = xstat2, sam = sam, mat = mat, loglambdacut = loglambdacut, ybarcut = ybarcut, ybarestimate = ybarestimate, plt2 = plt2)
}

ui <- fluidPage(
  
  titlePanel("Hypothesis Testing: Normal Distribution"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("iter",
                  "Number of iterations:",
                  min = 0,
                  max = 25000,
                  value = 1000,
                  step = 1),
      
      sliderInput("alpha", 
                  "Alpha value:",
                  min = 0,
                  max = 1,
                  value = 0.02, 
                  step = 0.01)
    ),
    
    mainPanel(
      plotOutput("hist1"),
      plotOutput("hist2")
    )
  )
)

server <- function(input, output) {
  
  alpha <- reactive(input$alpha)
  iter <- reactive(input$iter)
  
  p1 <- reactive({
    mylambda1(alpha = alpha(),
             iter = iter())
  })
  
  p2 <- reactive({
    mylambda2(alpha = alpha(),
             iter = iter())
  })
  
  output$hist1 <- renderPlot({
    
    p1()$plt1
    
  })
  
  output$hist2 <- renderPlot({
    
    p2()$plt2
    
  })
}

shinyApp(ui = ui, server = server)
