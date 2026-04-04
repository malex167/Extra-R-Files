Q1 <- punif(0.6)-punif(0.4)
Q1
l <- readxl::read_xls("ASPENHTS.XLS")
l
Q2 <- IQR(l$DIAMETER)/sd(l$DIAMETER)
Q2

mynorm <- function(d,ind){
  IQR(d[ind])/sd(d[ind])
}

bt <- boot::boot(data = l$DIAMETER, 
                 statistic = mynorm, 
                 R = 1000,
                 sim = "ordinary")

windows();plot(bt)
boot::boot.ci(boot.out = bt,
              conf = c(0.90, 0.95),
              type = "perc")

Q4 <- 3*(0.07)^2
Q4
Q5 <- 1/16
Q5
Q6 <- (1-exp(-1))-(1-exp(-9/100))
Q6
Q7 <- pbeta(0.6, 5, 6, lower.tail=TRUE)-pbeta(0.2, 5, 6, lower.tail=TRUE)
Q7
fx <- function(x){
  out <- (x^5*(1-x)^2)
}
A <- integrate(fx,0,1)
Q8 <- 1/A[[1]]
Q8
Q9 <- 2 / (2+9)
Q9
Q10 <- True