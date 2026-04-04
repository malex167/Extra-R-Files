set.seed(32)

my_list <- list()
myexp <- function(n, ...){
  y=rexp(n)
  m <- mean(y)
  return(m)
}

for (i in (1:10000)){
  myexp(100)
  my_list[i] <- myexp(100)
}
data <- as.numeric(unlist(my_list))

hist(data,main="Relative Frequency Histogram for the Mean of Y",
     col="Purple")
?ln
?hist

set.seed(32)

(2/3)/(2/9)

myexp <- function(n, ...){
  set.seed(32)
  graphics.off()
  w=runif(n,0,1)
  y=sqrt(-1*(log(-w)))
  h <- hist(y,freq=FALSE,
  main="Simulation of Theorem 6.7 where n = 5",
  col = "Blue",
  ...)
}
myexp(5)
myexp(500)
myexp(1000,nclass=40)
