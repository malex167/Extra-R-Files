y <- matrix(c(0,1,2,3,4), byrow = FALSE)
y
py <- matrix(c(0.09, 0.30 , 0.37, 0.20, 0.04), byrow = FALSE)
py
Q1 <- sum(y * py)

Q1

var <- matrix((y - Q1)^2, byrow = FALSE)
var * py
Q2 <- sum(var * py)
Q2

Q3
mgfh <- function(t, k){
  if (t == 0) {
    mu <- sum(y^k * py)
    print(mu)
  }
}
mgfh(0,1)
mgfh(0,2)
Q5

Q6 <- 6
mgfh(0,0)
