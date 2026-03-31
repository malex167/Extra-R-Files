x <- matrix(c(1,2,5,
              4,1,6,
              4,0,5), ncol = 3, byrow = TRUE)
x
S <- cov(x)
S
det(S)
library(psych)
tr(S)

xbar <- colMeans(x)
xbar <- matrix(rep(xbar, 3), ncol = 3, byrow = TRUE)
xbar

D <- x - xbar
D
det(D)

eigen(D)
eigen(S)

library(readxl)
df <- read.csv("MEASUREMENTS.csv")
head(df)

df <- as.matrix(df)
df
S <- cov(df)
S
eigen(S)

c <- matrix(c(2,1,3), ncol = 1)
c
cx_var <- t(c) %*% cov(df) %*% c
cx_var

x <- matrix(c(1,2,5,
              4,1,6,
              3,0,3), ncol = 3, byrow = TRUE)
S <- cov(x)
S
eigen(S)
R <- cor(x)
R
acos(R)
