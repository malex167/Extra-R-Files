part1 <- function(N, n, gamma, p) {
  nposd <- N:n
  fun1 <- (1 - g - pbinom(N, nposd, p))
  Obj <- data.frame(Objective = fun1, n = nposd)
  
  final <- Obj |>
    mutate(absn = abs(Objective))
  
  min1 <- which.min(final$absn)
  
  plt1 <- final |>
    ggplot(aes(x = n, y = Objective)) +
    geom_point((aes(x = n, y = Objective)), 
               fill = 'blue', 
               shape = 21, 
               size = 3) +
    geom_line() +
    theme_classic() +
    geom_hline(yintercept = 0, color = 'red') +
    geom_vline(xintercept = nposd[min1], color = 'red') +
    ggtitle("Objective vs. n to find optimal tickets sold",
            subtitle = paste("(", nposd[min1], ")", "gamma = ", g, "N = ", N, "discrete"))
  
  print(plt1)
}

part2 <- function(N, n, gamma, p) {
  nposc <- runif(n/2, N, n)
  mu <- nposc*p
  sd <- sqrt(nposc*p*(1-p))
  
  fun2 <- (1 - g - pnorm(N + 0.5, mu, sd))
  data <- data.frame(Objective = fun2, n = nposc)
  absn <- abs(fun2)
  min2 <- which.min(absn)
  
  plt2 <- data |>
    ggplot(aes(x = n, y = Objective)) +
    geom_line() +
    theme_classic() +
    geom_hline(yintercept = 0, color = 'blue') +
    geom_vline(xintercept = nposc[min2], color = 'blue') +
    ggtitle("Objective vs. n to find optimal tickets sold",
            subtitle = paste("(", nposc[min2], ")", "gamma = ", g, "N = ", N, "continuous"))
  
  print(plt2)
}

ui <- fluidPage(
  
  titlePanel("Overbooking Problem: Project 1 (Alex Force)"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("n",
        "Possible maximum value of n",
        min = 1,
        max = 400,
        value = 200),
      
      sliderInput("N",
                  "Possible values for N",
                  min = 1,
                  max = 400,
                  value = 200),
      sliderInput("g",
                  "Possible values for gamma",
                  min = 0,
                  max = 1,
                  value = 0.2),
      sliderInput("p",
                  "Possible values for P",
                  min = 0,
                  max = 1,
                  value = 0.95),
      
      
      actionButton("run", "Test with new Parameters")),
    
    mainPanel(
      plotOutput("plot1"),
      plotOutput("plot2")
    )
  )
)

server <- function(input, output) {
  
  output$plot1 <- renderPlot({ 
    
    isolate(part1(N = input$N,
               n = input$n,
               gamma = input$g,
               p = input$p))
    
    input$run
  })
  
  output$plot2 <- renderPlot({
    
    isolate(part2(N = input$N,
                  n = input$n,
                  gamma = input$g,
                  p = input$p))
    
    input$run
  })
}

shinyApp(ui, server)
