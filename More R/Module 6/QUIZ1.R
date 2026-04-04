?pbinom
pbinom(50, 20, 0.6)

p <- pbinom(0:30, 20, 0.6)

names(p) = 0:30

ind <- is.element(0:30, 20)
ind
col <- rep(1,31)
col[ind] <- 1

p

library(tidyverse)

l <- 1-0.8744010
cl <- 1-l
cl
