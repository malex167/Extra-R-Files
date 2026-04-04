library(shiny)
library(dplyr)
library(ggplot2)

myrebase <- function(df = epoxy,SYSTEM_base, EXP_base){
  df$`EXP-TIME` = relevel(df$`EXP-TIME`, as.character(EXP_base))
  df$SYSTEM = relevel(df$SYSTEM, as.character(SYSTEM_base))
  df
}

gginterval <- function(df, alpha){
  plt <- df |>
    ggplot(aes(x = `EXP-TIME`, y = CORRATE, fill = `EXP-TIME`)) +
    geom_boxplot() + geom_point()
  
  ylm <- lm(CORRATE ~ SYSTEM + `EXP-TIME`, data = df)
  sm <- summary(ylm)
  pm <- c(-1, 1)
  talpha2 <- qt(1 - alpha/2, ylm$df.residual)
  betahat <- sm$coefficients[,1]
  stderr <- sm$coefficients[,4]
  ci <- matrix(ncol = 2, nrow = length(betahat))
  betas <- matrix(ncol = 1, nrow = length(betahat))
  for (i in 1:length(betahat)){
    ci[i,] <- betahat[i] + pm * talpha2 * stderr[i]
  }
  
  for (i in 1:length(betahat)){
    betas[i] <- paste0("beta", i - 1)
  }
  
  ci <- data.frame( beta = betas, ci)
  colnames(ci) <- c("Beta", "Lower", "Upper")
  
  list(beta_values = betahat,
       confidence_intervals = ci[-1, ],
       plt = plt)
}

ui <- fluidPage(
  
  titlePanel("Re-based Data Selection: Epoxy DataFrame"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("alpha", 
                  "Alpha value:",
                  min = 0,
                  max = 1,
                  value = 0.05, 
                  step = 0.01),
    
    selectInput("EXPTIME",
                "EXP-TIME Re-Base:",
                c("1 Day" = "1",
                  "60 Days" = "60",
                  "120 Days" = "120")),
    
    selectInput("SYSTEM",
                "SYSTEM Re-Base:",
                c("SYSTEM 1" = "1",
                  "SYSTEM 2" = "2",
                  "SYSTEM 3" = "3",
                  "SYSTEM 4" = "4"))
    ),
    
    mainPanel(
      plotOutput("plt"),
      tableOutput("conf")
    )
  )
)

server <- function(input, output) {
  
  alpha <- reactive(input$alpha)
  exp <- reactive(input$EXPTIME)
  system <- reactive(input$SYSTEM)
  
  df <- reactive({
    myrebase(df = epoxy, 
             SYSTEM_base = system(), 
             EXP_base = exp())
  })
  
  data <- reactive({
    gginterval(df(), alpha())
  })
  
  
  output$plt <- renderPlot({
    
    data()$plt
    
  })
  
  output$conf <- renderTable({
    data()$confidence_intervals
  })
  
}

shinyApp(ui = ui, server = server)
