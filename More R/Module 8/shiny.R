library(shiny)

mysimA <- function(iter) {

  Asim <- runif(iter, 0, 1)
  q <- quantile(Asim, prob=c(0.25, 0.5, 0.975))
  meanA <- mean(Asim)
  varA <- var(Asim)
  varATheoretical <- 1/12
  hist(Asim, freq = FALSE)
  abline(h = 1, col = 'blue', lwd = 2)

  l <- list(q = q,
            meanA = meanA,
            varA = varA,
            varATheoretical = varATheoretical)

  print(l)
}

mysimB <- function(iter) {

  Bsim <- rgamma(iter, 2, 1)
  q <- quantile(Bsim, prob=c(0.25, 0.5, 0.975))
  meanB <- mean(Bsim)
  varB <- var(Bsim)
  varBTheoretical <- 2

  hist(Bsim,
       freq = FALSE,
       xlim = c(0, 15),
       ylim = c(0, 0.4))
  curve(dgamma(x, 2, 1),
        add = TRUE,
        col = 'blue',
        lwd = 2)

  l <- list(q = q,
            meanB = meanB,
            varB = varB,
            varBTheoretical = varBTheoretical)

  print(l)
}

rmyF <- function(iter) {

  val <- vector(mode = "numeric", length = iter)
  op <- vector(mode = "numeric", length = iter)
  B <- seq(0, 20, length = 10000)
  G <- function(B) {

    abs(-w + B*exp(-B) + exp(-B))

  }

  for (i in 1:iter) {
    w <- runif(1)
    n <- G(B)
    ind <- which.min(n)
    val[i] <- B[ind]
  }

  w_F <- val

  hist(w_F,
       freq = FALSE,
       ylim = c(0, 0.4),
       xlab = "B")
  curve(dgamma(x, 2, 1),
        col = 'blue',
        lwd = 2,
        add = TRUE)
}

ui <- fluidPage(
  titlePanel("Lab 8: w-F Simulation (Alex Force)"),

  sidebarLayout(
    sidebarPanel(
      sliderInput("iter",
                  "Iterations",
                  min = 1,
                  max = 10000,
                  value = 200),


      actionButton("run", "Test with new Parameters")),

    mainPanel(
      plotOutput("plot1"),
      plotOutput("plot2"),
      plotOutput("plot3")
    )
  )
)

server <- function(input, output, session) {

  output$plot1 <- renderPlot({

    isolate(mysimA(iter = input$iter))

  input$run
})

output$plot2 <- renderPlot({

  isolate(mysimB(iter = input$iter))

  input$run
})

output$plot3 <- renderPlot({

  isolate(rmyF(iter = input$iter))

  input$run
})
}
shinyApp(ui, server)
