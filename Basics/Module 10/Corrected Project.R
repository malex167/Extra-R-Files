ymax <- function(n,iter, mi,M){
  y <- runif(n = iter*n, 
             min = mi,
             max = M)
  data <- matrix(data = y,
                 nrow = n, 
                 ncol = iter)
  MM <- apply(X = data,
              MARGIN = 2, 
              FUN = max)
  fmax <- function(y){
    n*(y/(M-mi))^(n-1)*(1/(M-mi))
  }
  
  hist(x = MM, 
                   xlab = "Simulated maximum value of the sample", 
                   main = "Ymax order stats",
                   freq=FALSE)
  curve(fmax, add=TRUE)
  invisible(list(maxun = MM))
    
  }
  
  l <- ymax(n = 10, iter = 100000, mi = 0,M = 200)
  