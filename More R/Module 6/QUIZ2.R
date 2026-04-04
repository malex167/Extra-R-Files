k <- 200
npos <- 1:500
g <- 0.2
p <- 0.95

absf <- abs(1-g-pbinom(k,size = npos, p = p))
n <- which.min(absf)
n
plot(absf)


myf <- function(n){
  (n-4.55)^3
}

curve(myf(x), xlim = c(0,8), xlab = "npos")
curve(abs(myf(x)), col = "blue", lwd = 2,add = TRUE)
abline(v = 4.55, lwd = 2)
npos <- 0:8 # possible n values
yabs <- abs(myf(npos))
npos
yabs
newn <- which.min(yabs)
newn

df <- data.frame(x = npos)
dfp <- transform(df, y = yabs)
dfp

library(dplyr)
windows()
myf <- function(n) {
  (n-4.55)^3
}

curve(myf(x), 
      xlim = c(0,8), 
      xlab = "npos (cont) ", 
      ylab = "myf")

curve(abs(myf(x)), col = "blue", lwd = 2,add = TRUE)
abline(v = 4.55, lwd = 2)
npos <- seq(4,6,by = 0.05) # possible n values
yabs <- abs(myf(npos))

yabs
length(npos)
length(yabs)
min <- which.min(yabs)
min
npos[12]
npos
abs(myf(4.55))


lelep <- function(lwr, upr, dist, ...) {
  stopifnot(lwr <= upr)
  p <- switch(
    dist,
    binom = pbinom(upr, ...) - pbinom(lwr, ...),
    norm = pnorm(upr, ...) - pnorm(lwr, ...)
  )
  p
}
lelep(1,3,"binom", size = 10, prob = 0.5)
?dnbinom      
level <- 0.92
cl <- 0.85    
k <- 10
p <- 0.15

npos <- 1:150
absf <- abs(1-cl-pbinom(k, npos, p))
min <- which.min(absf)
min
plot(absf)
ns <- sort(absf)
ns
l <- list(ns = ns[1:2], n = min)
print(l)
6/40

p <- 0.001
k <- 5
pnbinom(4,5,0.001)
?pbinom
pgeom(5, 0.001)
