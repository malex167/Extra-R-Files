objs <- mget(ls("package:base", all = TRUE), inherits = TRUE)
funs <- Filter(is.function, objs)

# Computing standard deviation

install.packages("magrittr")
library(magrittr)

square <- function(x) x^2
deviation <- function(x) x - mean(x)
x <- runif(100)
x |>
  deviation() |>
  square() |>
  mean() |>
  sqrt()
# pipe ("and then") continually through functions

x <- 1
g04 <- function() {
  y <- 2
  i <- function() {
    z <- 3
    c(x, y, z)
  }
  i()
}
g04()

c <- 10
c(c = c)

f <- function(x) {
  f <- function(x) {
    f <- function() {
      x ^ 2
    }
    f() + 1
  }
  f(x) * 2
}
f(10)

x <- 1
f <- function(x){
  x^2
}

g <- function(x){
  x + 1
}
f(g(x))

x |>
  g() |>
  f()

y <- 3

f <- function(){
  
  x <- 2
  
  x^2*y
  
}
?stats
f()

mytailness <- function(x, ...){
  l <- boxplot(x, ...)
  list( outliers = l$out, x = x)
}
set.seed(20);data <- c(rnorm(n = 100,mean = 0,sd = 1), 1:10)
mytailness(x = data, range = 1.5, plot = FALSE)

myhist <- function(x,...){
  h <- hist(x, 
            ...,
            plot = FALSE, 
            warn.unused = FALSE)
  
  ratio <- h$density/max(h$density)
  
  hist(x,
       ...,
       col = rgb(ratio, ratio ^ 2, 0))
  
  list(density = h$density,
       mids = h$mids ,
       extopt = ...names())
  
}
set.seed(23);data2 <- rnorm(n = 80,mean = 0,sd = 1)
windows();myhist(x = data2, 
                   breaks = "FD", 
                   xlab = "New data", 
                   main = "New Histogram")
?graphics::hist
prcomp(boxplot)

x <- read.csv(choose.files())
test <- function(x, var, ...){
  p <-ggplot(x, aes(x = .data[[var]])) +
    geom_boxplot(...)
  
  out <- layer_data(p)
  print(out)
}
test(x = x,var = 'MILE')
library(ggplot2)
