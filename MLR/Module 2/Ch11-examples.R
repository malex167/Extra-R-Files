# FLAG
library(dplyr)
library(ggplot2)
v <- Intro2R::myreadxl()
flag <- v$FLAG
head(flag)
tail(flag)

flag2 <- flag %>% 
  relocate(DISTRICT, STATUS,  .after = DAYSEST ) %>% 
  mutate(STATUS = factor(STATUS), DISTRICT = factor(DISTRICT)) 

head(flag2)
  
flag2 %>% group_by(DISTRICT,STATUS) %>% summarize(n = n(), meanC = mean(COST))

tab <- table(flag2$DISTRICT, flag2$STATUS, dnn = list("DISTRICT","STATUS"))
tab

windows();barplot(tab, beside = TRUE,  col = 1:2, xlab = "STATUS")
legend("topright",legend = c("DISTRICT_0","DISTRICT_1"), fill = c(1,2))
title("Base R Barplot on the FLAG data")

#Review
graphics.off()

spruce <- v$SPRUCE

windows(); plot(Height ~ BHDiameter, 
                pch = 21, 
                bg = "green",
                cex = 1.2, 
                main = "SLR, SPRUCE data", spruce)

ylm <- lm(Height ~ BHDiameter, data = spruce)
summary(ylm)
abline(ylm,lwd = 3, col = "blue")

myrss <- function(x, list = TRUE){ # x a vector
  a <- x[1]
  b <- x[2]
  r <- spruce$Height-(a + b*spruce$BHDiameter) 
  r <- as.matrix(r)
 if(list == TRUE){
   l <-  list(r = r, RSS = t(r) %*% r)
 }
 else({
   l <- t(r) %*% r # RSS
 })
 
 l
}

grd <- expand.grid(a = seq(8,10,length = 100), b = seq(0.4,0.5, length = 100))
head(grd)
zz <- apply(grd,1,myrss, list = FALSE)
length(zz)
grd2 <- within(grd, z <- zz)

grd2[which.min(zz),] # minimize cost

windows();scatterplot3d::scatterplot3d(grd2, 
                                       xlab  = expression(hat(beta)[0]),
                                       ylab = expression(hat(beta)[1]),
                                       zlab = expression(SSE),
                                       main = "Loss function",
                                       highlight.3d = TRUE,
                                       )
myrss(coef(ylm),list = TRUE)



windows();animation::least.squares(x = spruce$BHDiameter,
                                   y = spruce$Height, 
                                   b.range = c(0,1),
                                   ani.type = "slope")

windows();animation::least.squares(x = spruce$BHDiameter,
                                   y = spruce$Height, 
                                   a.range = c(8,11),
                                   ani.type = "intercept")

#11.1

X <- matrix(c(1,1,1,2,1,3,1,4,1,5), nrow = 5, ncol = 2, byrow = TRUE)
X
Y <- matrix(c(1,1,2,2,4), nrow = 5, ncol = 1)
Y

betahat <- solve(t(X) %*% X) %*% t(X) %*% Y
betahat

x <- X[,2]
y <- Y[,1]

ylm <- lm(y ~ x)
class(ylm)
methods(class = "lm")

summary(ylm)
coef(ylm)

windows();plot(y ~ x, 
     pch = 21, 
     bg = "blue", 
     cex = 1.1,
     main = "Simple Linear Regression")
abline(ylm, lwd = 2, col = "green")

# 11-3

X <- matrix(c(1,1,1,1,2,2,1,3,2,1,4,4,1,5,3), nrow = 5, ncol = 3, byrow = TRUE)
X
Y <- matrix(c(1,1,2,2,4), nrow = 5, ncol = 1)
Y

betahat2 <- solve(t(X) %*% X) %*% t(X) %*% Y
betahat2

#Ex11-3

SSE <- t(Y) %*% Y - t(betahat2) %*% t(X) %*% Y
SSE

C <- solve(t(X) %*% X)
C

diag(solve(t(X) %*% X))
