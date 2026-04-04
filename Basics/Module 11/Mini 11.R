y<- c(10.03641, 10.06392, 10.20075, 10.17549, 10.04337, 10.03139, 10.19933, 10.11292, 10.21864, 10.01266)

y<- c(10.03641, 10.06392, 10.20075, 10.17549, 10.04337, 10.03139, 10.19933, 10.11292, 10.21864, 10.01266)
fy <- function(y,theta){
  exp(-1*(y-theta))
}

plot(fy(theta=10))

m <- mean(y)     

ymin <- 10*((1-(1-exp(10.3-10.3)))^9)*exp(10.3-10.3)
ymin

test <- 10*exp(-10*(10.3-m))
test

myf <- function(n,iter, mi,M){
  y <- runif(n = iter*n, 
             min = mi,
             max = M)
  data <- matrix(data = y,
                 nrow = n, 
                 ncol = iter)
  