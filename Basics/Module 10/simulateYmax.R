ymax <- function(n,iter, mi,M){
  y <- runif(n = iter*n, 
             min = mi,
             max = M) # random vector from uniform
  data <- matrix(data = y,
                 nrow = n, 
                 ncol = iter) # Holds simulated data
  MM <- apply(X = data, 
              MARGIN = 2, 
              FUN = max) # apply max() to the columns of data
  
  hist(x = MM, 
       xlab = "Simulated maximum value of the sample", 
       main = "Dr Stewart's Ymax order stats")
  
  invisible(list(maxun = MM)) # invisible list
  
}

l <- ymax(n = 30, iter = 1000, mi = 10,M = 100)
