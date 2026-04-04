library(MYREAD)
install.packages("readxl")
install.packages("tidyverse")
library(readxl)
library(tidyverse)

graft <- myread("Grafting.xls")
graft

df <- graft |>
  slice(-7)

ylm <- lm(GE ~ IC + CC + RTEMP + RTIME, data = graft)
summary(ylm)

x <- model.matrix(ylm)
y <- model.frame(ylm)[,1]
x
y
xx <- t(x) %*% x
xy <- t(x) %*% y

beta <- solve(xx) %*% t(x) %*% y
beta
pm <- c(-1, 1)
talpha2 <- qt(1- 0.2/2, ylm$df.residual)
talpha2
i <- solve(xx)
i
sum <- summary(ylm)

RSS <- t(y) %*% y - t(beta) %*% t(x) %*% y
s2 <- RSS / (length(y) - length(beta))
s2
sqrt(s2)
RSS
sum
beta
sum$coefficients
sum
sum$coefficients[4]
beta[4]
sum$coefficients[9]
ci_calc <- beta[4] + pm * talpha2 * 0.3054
cib1 <- sum$coefficients[4] + pm * talpha2 * sum$coefficients[9]
cib1
ci_calc
11.22062^2


ylm2 <- lm(GE ~ IC + CC + RTEMP, data = graft)
summary(ylm2)
sum

mc <- myread("MCDATA.xls")
mc
with(mc, cor(X1,X2))
cor(mc$X1, mc$X2)

ylm <- lm(Y ~ X1 + X2, data = mc)
summary(ylm)

pf(39220, 2, 12, lower.tail = FALSE)
pf(3.922e+04, 2, 12)

new <- lm(X2 ~ X1 + 10, mc)
df2 <- mc |>
  mutate(X2 = X1 + 10)
df2

ylmn <- lm(Y ~ X1 + X2, df2)
summary(ylmn)
df2

x <- model.matrix(ylmn)
x
xx <- t(x) %*% x
xx
xx[3,3]
