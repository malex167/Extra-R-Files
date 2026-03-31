p <- read.csv("C:/Users/tcaal/Downloads/paired.csv")
head(p)

t.test(p$x1, p$x2, paired = TRUE)
t.test(p$x1, p$x2, paired = FALSE)

qt(0.05/2, 39, lower.tail = FALSE)

library(JWREAD)

sweat <- jwread("T5-1.DAT")
head(sweat)
dim(sweat)
df <- sweat[-c(20), ]
dim(df)
tail(sweat)
tail(df)
x <- as.matrix(df)
x
xbar <- colMeans(x)
xbar
mu0 <- matrix(c(4,50, 10), ncol = 1)
mu0
S <- cov(x)
S
sin <- solve(S)
sin
n <- dim(x)[1]
n
p <- dim(x)[2]
p
Tsq <- n * t(xbar - mu0) %*% sin %*% (xbar - mu0)
Tsq
((n - 1) * p)/(n - p) * qf(0.9, p, n - p)
((19 -1) * 3)/(19 - 3) * qf(0.9, 3, 16)

myTsq <- function(df, mu0, alpha){
  xbar <- colMeans(df)
  S <- cov(df)
  sin <- solve(S)
  n <- dim(df)[1]
  p <- dim(df)[2]
  
  Tsq <- n * t(xbar - mu0) %*% sin %*% (xbar - mu0)
  crit <- ((n - 1) * p)/(n - p) * qf(1 - alpha, p, n - p)
  list(Tsq = Tsq,
       crit = crit)
}

x <- matrix(c(2, 12,
              8, 9,
              6, 9,
              8, 10), ncol = 2, byrow = TRUE)
mu <- matrix(c(7, 10), ncol = 1)
x
mu
myTsq(df = x, mu0 = mu, alpha = 0.05)



df <- jwread("T5-2.DAT")
head(df)
newdf <- df[-c(1,87),]
dim(newdf)
mat <- as.matrix(newdf)

means <- colMeans(mat)
means[1]
S <- cov(mat)
S
n <- dim(mat)[1]
n
p <- dim(mat)[2]
p
alpha <- 0.05
crit <- ((n - 1) * p)/(n - p) * qf(1 - alpha, n - 1, n - p)

means[1] - sqrt(crit) * sqrt(S[1,1] / n)
S[1,2]
(means[1] - means[2] + means[3]) - sqrt(crit) * sqrt((S[1,1] + S[2,2] + S[3,3] - 2 * S[1,2] - 2*S[1,3])/n)
