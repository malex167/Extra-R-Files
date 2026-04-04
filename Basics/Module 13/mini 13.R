library(readxl)
data <- read_excel("PATENT.xls")
?var.test
TW <- var.test(data$Text,data$Witness)$conf.int
TI <- var.test(data$Text,data$Intersection)$conf.int
IW <- var.test(data$Intersection,data$Witness)$conf.int
TW
TI
IW
myf <- function(x){
  ttw <- t.test(data$Text,data$Witness,mu=0, var.equal = TRUE)
  tti <- t.test(data$Text,data$Intersection,mu=0,var.equal = TRUE)
  tiw <- t.test(data$Intersection,data$Witness,mu=0,var.equal = TRUE)
  print(ttw)
  print(tti)
  print(tiw)
  boxplot(data,
          main="Zinc Measurements for 3 Locations",
          ylab = "Zinc Level",
          col = c("Red","Green","Blue"))
}

myf(data)
