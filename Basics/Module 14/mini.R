library(readxl)
data <- read_excel("VOLTAGE.xls")
old <- data[data$VOLTAGE & data$LOCATION=="OLD",]
new <- data[data$VOLTAGE & data$LOCATION=="NEW",]
total <- data.frame(old$VOLTAGE, new$VOLTAGE)
windows();boxplot(total, 
                  col = c("Green","Red"),
                  xlab = "Location",
                  ylab = "Voltage",
                  main = "Voltage to Location",
                  range=1.5,
                  bg = "Blue",
                  pch = 21)
var.test(old$VOLTAGE,new$VOLTAGE,conf.level=0.95)


t.test(new$VOLTAGE,old$VOLTAGE,conf.level=0.95)


# This function must be rewritten to create the measures required above. It will serve as a source of useful code and ideas.

myboot <- function(x,y, iter = 1000, alpha = 0.05,beta=0.5){ 
  nx <- length(x)
  ny <- length(y)
  
  samx <- sample(x=x, size = iter*nx,replace = TRUE )
  samy <- sample(x=y, size = iter*ny,replace = TRUE )
  
  dataMat <- matrix(samx-samy, nrow = nx,ncol = iter)
  
  varr <- apply(dataMat, 2, var)
  
  quantile(varr,c(alpha/2,beta))
}

myboot(x = old$VOLTAGE, y = new$VOLTAGE, iter = 100000, alpha = 0.05, beta = 0.5)
