library(ggplot2)
library(shiny)
library(dplyr)

ddt <- read.csv("DDT.CSV")

ciNonSym <- function(df, cat, alpha, alpha2, mu0, epsilon, ...){
  
  t <- c(qt(1 - (alpha - alpha2), length(df) - 1, lower.tail = FALSE), 
         qt(alpha2, length(df) - 1, lower.tail = FALSE))
  
  ci <- c(mean(df) + t[1] * sd(df)/sqrt(length(df)), mean(df) + t[2] * sd(df)/sqrt(length(df)))
  
  
  inout <- if_else(df > as.numeric(ci[1]) & df < as.numeric(ci[2]), "in", "out")
  
  ball <- mu0 + c(-epsilon, epsilon)
  new <- as.data.frame(cbind(cat, df, inout))
  test <- ifelse(ball[1] > ci[1] & ball[2] < ci[2], "TRUE", "FALSE")
  
  p <- new |>
    ggplot(aes(x = as.numeric(df), fill = inout)) +
    facet_wrap(~cat) +
    geom_histogram(...) +
    xlab("x") +
    ggtitle(paste0("DDT Histogram:", " alpha = ",alpha, " alpha2 = ", alpha2))
  
  list(ci = ci, t = t, test = test, ball = ball, p = p)
}

ui <- fluidPage(
  
  # Application title
  titlePanel("Test of Hypotheses"),
  
  # Sidebar with a slider input for number of bins 
  sidebarLayout(
    sidebarPanel(
      sliderInput("alpha",
                  "Alpha value:",
                  min = 0,
                  max = 1,
                  value = 0.05,
                  step = 0.01),
      
      sliderInput("alpha2", 
                  "Alpha2 value:",
                  min = 0,
                  max = 1,
                  value = 0.02, 
                  step = 0.01),
      
      numericInput("mu0", 
                  "mu0 value:",
                  min = 0,
                  max = 2000,
                  value = 45, 
                  step = 1),
      
      numericInput("epsilon", 
                  "epsilon value:",
                  min = 0,
                  max = 1000,
                  value = 1, 
                  step = 1),
      
      sliderInput("bins", 
                  "bin size:",
                  min = 1,
                  max = 100,
                  value = 25, 
                  step = 1),
      
      selectInput(inputId = "category",
                  label = "Category:",
                  choices = c("RIVER", "SPECIES")),
      
      selectInput(inputId = "variable",
                  label = "Variable:",
                  choices = c("LENGTH", "WEIGHT", "DDT"))
  ),
    
    # Show a plot of the generated distribution
    mainPanel(
      plotOutput("hist", click = "plot_click"),
      textOutput("t1"),
      textOutput("t2"),
      textOutput("t3"),
      textOutput("t4")
    )
  )
)

server <- function(input, output) {
  
  alpha <- reactive(input$alpha)
  alpha2 <- reactive(input$alpha2)
  mu0 <- reactive(input$mu0)
  epsilon <- reactive(input$epsilon)
  bins <- reactive(input$bins)
  category <- reactive(input$category)
  variable <- reactive(input$variable)
  
  val <- reactive({
    i <- ifelse(variable() == "LENGTH", 4, ifelse(variable() == "WEIGHT", 5, 6))
    list(df = ddt[,i])
  })
  
  ct <- reactive({
    i <- ifelse(category() == "RIVER", 1, 3)
    list(df2 = ddt[,i])
  })
  
  v <- reactive({
    ciNonSym(df = val()$df,
             cat = ct()$df2,
             alpha = alpha(),
             alpha2 = alpha2(),
             mu0 = mu0(),
             epsilon = epsilon(),
             bins = bins())
  })
  
  observeEvent(input$plot_click, {
    updateNumericInput(inputId = "mu0", value = input$plot_click$x)
  })
  
  output$hist <- renderPlot({
    v()$p
  })
  output$t1 <- renderText({
    c("Confidence Interval", "(", v()$ci[1], ",", v()$ci[2], ")")
})
  output$t2 <- renderText({
    c("t values:", "(", v()$t[1], ",", v()$t[2], ")")
  })
  output$t3 <- renderText({
    c("Hypothesis Test:", v()$test)
  })
  output$t4 <- renderText({
    c("Ball values:", "(", v()$ball[1], ",", v()$ball[2], ")")
  })
}

shinyApp(ui = ui, server = server)

