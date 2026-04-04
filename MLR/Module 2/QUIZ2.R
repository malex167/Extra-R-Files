library(MYREAD)
fire <- myread("FIREDAM.xls")
head(fire)

ylm <- lm(DAMAGE ~ DISTANCE, fire)
windows();plot(ylm)
plot(fire$DISTANCE, fire$DAMAGE)
s <- summary(ylm)

b_1 <- 4.9193

alpha <- 0.1
pm <- c(-1, 1)
talpha2 <- qt(1-alpha/2, ylm$df.residual)
talpha2
cib1 <- s$coefficients[2] + pm * talpha2 * s$coefficients[4]
ylm$coefficients[2]
s$coefficients[4]
cib1

predict(ylm, newdata = data.frame(DISTANCE = 5), interval = "prediction", level = 0.85 )

r2 <- 0.9235
r <- sqrt(r2)
r

cor(fire$DAMAGE, fire$DISTANCE)

m <- as.matrix(fire)
m
m[12,2]


predict(ylm, newdata = data.frame(DISTANCE = 3.5), interval = "confidence", level = 0.92)

X <- model.matrix(DAMAGE ~ DISTANCE, fire)
Y <- matrix(fire$DAMAGE)
X
Y
betahat2 <- solve(t(X) %*% X) %*% t(X) %*% Y
betahat2

#Ex11-3

SSE <- t(Y) %*% Y - t(betahat2) %*% t(X) %*% Y
SSE
s

C <- solve(t(X) %*% X)
C


new <- model.matrix(DAMAGE ~ DISTANCE, fire)
new

summary(ylm)

ylm2 <- 