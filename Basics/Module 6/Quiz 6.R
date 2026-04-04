myfunction <- function(y){
  out <- (2/3)*(2-y)
  }
integrate(myfunction, 0,1)

Q1 <- 2/3
Q2 <- (2/3)*(1-(0.5^2)/2)
Q2
Q3 <- 1
myf <- function(y){
  return((2/3)*(2*y-(y^2)/2))
}
myf(0.5)
myf(0.6)-myf(0.1)
(((2/3)*(2*0.6-(0.6^2)/2)))-(((2/3)*(2*0.1-(0.1^2)/2)))
#Q5
E <- function(y){
  return((2/3)*y*(2-y))
}
integrate(E,0,1)

Q6 <- exp(0.1)*2*(1-0.2)^(-1)
Q6

Q7 <- function(y){
  return(y^2)
}

Q7(0.7)-Q7(0.2)
integrate(Q7,0.2,0.7)
?deriv
ex = expression((1-2*t)^(-10/2))
one <- deriv(ex,"t")
deriv(one, "t")

dweibull(4,2,4)
Q10 <- function(t){
  return(t^3)
}
Q10(0.4)-Q10(0.1)
integrate(Q10, 0.1, 0.4)
