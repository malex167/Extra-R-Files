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
  fmax <- function(x){
    n*(x/(M-mi))^(n-1)*(1/(M-mi))
 windows();hist(x = MM, 
       xlab = "Simulated maximum value of the sample", 
       main = "Ymax order stats",
       freq=FALSE)
  curve(fmax, add=TRUE)
  invisible(list(maxun = MM))

}

l <- ymax(n = 10, iter = 100000, mi = 0,M = 200)

ymin <- function(n,iter, mi,M){
  y <- runif(n = iter*n, 
             min = mi,
             max = M)
  data <- matrix(data = y,
                 nrow = n, 
                 ncol = iter)
  MM <- apply(X = data, 
              MARGIN = 2, 
              FUN = min)
  hist(x = MM, 
       xlab = "Simulated minimum value of the sample", 
       main = "Ymin order stats",
       freq=FALSE)
}
  invisible(list(minun = MM))
  
}

l <- ymax(n=10, iter = 1000, mi = 0, M = 200)
