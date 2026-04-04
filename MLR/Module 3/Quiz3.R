library(readxl)
library(ggplot2)
library(dplyr)

dow <- read_xls("C:/Users/tcaal/Desktop/R/MLR/Module 3/DOWDRUG.xls")
head(dow)

ylm <- lm(RelRate ~ `SA-Vol`, data = dow)

plot(dow$RelRate ~ dow$`SA-Vol`)
plot(dow$`SA-Vol` ~ dow$RelRate)
x <- model.matrix(ylm)
x
xx <- t(x) %*% x
xx
i <- solve(xx)
i
y <- model.frame(dow$RelRate ~ dow$`SA-Vol`)
Y <- y[,1]

i %*% t(x) %*% Y

b <- solve(t(x) %*% x) %*% t(x) %*% y[,1]
b
SSE <- t(Y) %*% Y - t(b) %*% t(x) %*% Y
SSE

ylm

summary(ylm)
length(Y)
s2 <- SSE / (length(Y) - 2)
s2
2.013^2
sqrt(s2)
colnames(dow)[2] <- c('SAVol')
dow
ylm <- lm(RelRate ~ SAVol, data = dow)
ylm
predict(ylm, newdata = data.frame(SAVol = 1.2), interval = "confidence", level = 0.95 )

summary(ylm)

qt(1 - 0.05/2, 4)

a <- matrix(c(1, 2), ncol = 1)
a

t(a) %*% xx %*% a
length(Y)
ylm2 <- lm(RelRate ~ SAVol, data = dow)

RA <- 1 - ((6 - 1)/(6 - (2 + 1))) * (1 - 0.9779)
RA
