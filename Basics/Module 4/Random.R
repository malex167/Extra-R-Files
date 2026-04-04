x <- matrix(c(0,1,2,3,4,5,6), byrow = FALSE)
px <- matrix (c(0.1, 0.2, 0.2, 0.1, 0.2, 0.1, 0.1), byrow = FALSE)

mini <- function(){
  mean <- sum(x * px)
  var <- matrix((x - mean)^2, byrow = FALSE)
  variance <- sum(var * px)
  root <- sqrt(var)
  kur <- matrix(((x-mean)/sqrt(variance))^4, byrow = FALSE)
  kurtosis <- sum(kur * px)
  data <- list(mean = mean, variance = variance, kurtosis = kurtosis)
  return(data)
}
mini()
