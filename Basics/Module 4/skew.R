#skewness: Fisher standardized moment skewness
skew <- function(p){
  (1-2*p)/sqrt(p*(1-p))
}

windows();curve(skew, xlim = c(0,1))

# Skew 2
graphics.off()

skew2 <- function(p,...){
  
  skew <- (1-2*p)/sqrt(p*(1-p)) # Theory
  
  layout(mat = matrix(c(1,2), nrow = 1, ncol = 2), # break up graph space
         widths =  c(1,2)
  )
  
  curve(expr = (1-2*x)/sqrt(x*(1-x)), # Plot of all skewness stats
        main = "Skewness", 
        xlab = "Probability of success p",
        ylab = "Skewness, Fisher standardized moment",
        lwd = 2,
        col = "Red", 
        ...)
  
  abline(h = 0, # Horizontal and vertical reference lines
         v = 1/2, 
         lwd = 3)
  
  prob <- c(1-p,p)
  names(prob) <- c(0,1)
  
  barplot(height = prob, #Distribution of Y
          main = paste0("skewness = ", skew,"; ", "p = ", p),
          col = rgb(prob,0,0),
          xlab = "Y",
          ylab = "Probability")
  
  

  list( p = p, skew = skew) # named list 
}

windows();skew2(p = 0.8)
