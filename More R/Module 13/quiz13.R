fire <- read.csv("FIRE.csv")

head(fire)
ylm <- lm(DISTANCE ~ DAMAGE, fire)
summary(ylm)

ylm
library(ggplot2)
ylm$coefficients[2]
ggplot(fire, aes(x = DISTANCE, y = DAMAGE)) + geom_point()

n <- length(fire$DISTANCE)
iter <- 1000
sam <- sample(x = ylm$coefficients[2], size = n*iter, replace = TRUE)
mat <- matrix(sam, nrow = n, ncol = iter)

h1 <- hist(mat, plot = FALSE)
r1 <- h1$density/max(h1$density)

hist(h1, freq = FALSE)

residuals(ylm)

sig <- function (x) {
  r <- residuals(x)
  print(length(r))
  print(r^2)
  RSS <- sum(r^2)
  print(RSS)
  df <- length(r) - 2
  print(df)
  S2 <- RSS/df
  S2
}
sig(ylm)


firereg2 <- function(x){
  df <- dplyr::slice_sample(x,n = dim(x)[1],replace = TRUE)
  ylm <- lm(DAMAGE ~ DISTANCE, data = df)
  betas <- coef(ylm)
  c(bh1 = betas[1], bh2 = betas[2])
}

firereg2(fire)

fire2 <- lm(DAMAGE ~ DISTANCE, fire)
summary(fire2)









nor <- qnorm(mean())

n <- length(fire$DISTANCE)
n
iter <- 1000
sam <- sample(x = ylm$coefficients[2], size = n*iter, replace = TRUE)
mat <- matrix(sam, nrow = n, ncol = iter)

h1 <- hist(mat, plot = FALSE)
r1 <- h1$density/max(h1$density)





qt(1-0.05/2, 13)




library(dplyr)

fr <- fire |>
  mutate(distcenter = DISTANCE - mean(DISTANCE))

head(fr)

ylm2 <- lm(DAMAGE ~ distcenter, fr)
summary(ylm2)


firereg2 <- function(x){
  df <- dplyr::slice_sample(x,n = dim(x)[1],replace = TRUE)
  ylm <- lm(DAMAGE ~ DISTANCE, data = df)
  betas <- coef(ylm)
  c(bh1 = betas[1], bh2 = betas[2])
}
f <- firereg2(fire)
r1 <- replicate(1000, f[1], simplify = 'list')
r2 <- replicate(1000, f[2], simplify = 'list')
cor(r2, r1)
r2
r1


firereg <- function(x){
  df <- dplyr::slice_sample(x,n = dim(x)[1],replace = TRUE)
  ylm <- lm(DAMAGE ~ DISTANCE, data = df)
  coef(ylm)[2]
  
} 

firereg(fire)

betah1 <- replicate(1000, firereg(fire))
h <- hist(betah1, plot = FALSE)
r <- h$density/max(h$density)
windows(); hist(betah1, 
                las = 1, 
                col = rgb(r,r^2,0), 
                freq = FALSE, 
                main = "Distribution of the slope")
quantile(betah1, c(0.05/2, 1-0.05/2))