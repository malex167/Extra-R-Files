ptormore(k) <- function(k){
  if (k > 2){
    probB <- (factorial(k)*choose(365, k))/365^k
    probA <- 1 - probB
    probA
  }
}

ptormore(k=30)
