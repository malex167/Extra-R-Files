myboot <- function(x){
  xs <- sample(x = x,size = length(x),replace = TRUE)
  mean <- do.call(what = mean, list(x = xs)) # How does this work?
  var <- do.call(what = var, list(x = xs))
  sd <- do.call(what = sd, list(x = xs))
  IQR <- do.call(what = IQR, list(x = xs))
  list(mean = mean,
       var = var,
       sd = sd,
       IQR = IQR)
}

ddt <- read.csv("DDT.csv")

library(dplyr)

df <- ddt %>% filter(SPECIES == "SMBUFFALO") 
L <- df$LENGTH

library(shiny)

ui <- fluidPage(

    # Application title
    titlePanel("Bootstrapping"),

    # Sidebar with a slider input for number of bins 
    sidebarLayout(
        sidebarPanel(
            sliderInput("iter",
                        "Number of iterations:",
                        min = 100,
                        max = 10000,
                        value = 500,
                        step = 100),
            
            sliderInput("alpha", 
                        "Alpha value:",
                        min = 0,
                        max = 0.2,
                        value = 0.05, 
                        step = 0.01),
            
            selectInput(inputId = "fun",
                        label = "Function to calculate stats",
                        choices = c("mean","var","sd", "IQR") )
        ),

        # Show a plot of the generated distribution
        mainPanel(
           plotOutput("bootPlot"),
           textOutput("ci")
           
        )
    )
)


server <- function(input, output) {
  
  fun <- reactive(input$fun)
  iter <- reactive(input$iter)
  alpha <- reactive(input$alpha)

  v <- reactive({
    i <- ifelse(fun() == "mean", 1,
                ifelse(fun() == "var", 2,
                       ifelse(fun() == "sd", 3, 4)))
    xs <- matrix(replicate(10, expr = myboot(L)), ncol = 4, byrow = TRUE)
    ci <- quantile(as.numeric(xs[,i]), c(alpha()/2, 1-alpha()/2))
    list(xs = as.numeric(xs[,i]),ci = ci)
  })

    output$bootPlot <- renderPlot({
      
       h <- hist(v()$xs, freq = FALSE, plot = FALSE, warn.unused = FALSE)
       hcol <- h$density/max(h$density)
       hist(v()$xs, 
            xlab = "Length", 
            ylab = "Density", 
            main = paste0("SMBUFFALO lengths",", iterations=", iter()), 
            col = rgb(hcol, hcol^2, 0))
    },res = 96)
    
    output$ci <- renderText({
      v()$ci
    })
}

# Run the application 
shinyApp(ui = ui, server = server)
