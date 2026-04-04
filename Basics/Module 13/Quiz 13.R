Q1 <- qt(0.01,44,lower.tail=FALSE)
Q1
Q2 <- qt(0.025, 23, lower.tail=FALSE)
Q2
Q3 <- 1-0.0456
Q3
Q4 <- 0
Q5 <- 1

?t.test
library(readxl)
data <- read_excel("BIODEG.xls")
head(data)
new <- data[data$DIOXIDE & data$OIL=="Yes",]
new
Q6 <- t.test(new$DIOXIDE,conf.level = 0.85)$conf.int
Q6
Q7 <- paired 

light <- read_excel("REDLIGHT.xls")
head(light)
n <- (light$Before-light$After)

Q8 <- t.test(n, conf.level=0.95)$conf.int
Q8

t.test(light$Before-light$After,mu=0, conf.level=0.95)$conf.int
