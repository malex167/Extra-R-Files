library(readxl)
library(s20x)
n <- matrix(turn$Number, ncol = 3)
as.table(n)

tabturn <- as.table(n)
tabturn
rowdistr(tabturn)


turn <- read_xls("TURN.xls")
turn
freq1way(turn$Direction)
head(turn)
rowdistr(turn$Number)
t <- freq1way(turn$Number)
rowdistr(t)
m <- as.matrix(turn)
m
rowdistr(as.numeric(m[,2]))
class(m[,2])
windows();rowdistr(matrix(turn$Number, , 3), conf.level = 0.95)
r
r <- rowdistr(matrix(c(357, 321, 294),3, 3), conf.level = 0.96)
z = matrix(c(4,3,2,6,47,20,40,62,11,8,7,22,3,0,1,10), 4, 4)
rowdistr(z)
newtab <- table(turn)
newtab
n <- 972
n1 <- 357
n2 <- 321
n3 <- 294
p <- 1/3
np <- n * p
np
(n1 - np)^2/(np)
chi <- ((n1 - np)^2/(np) + (n2 - np)^2/(np) + (n3 - np)^2/(np))
chi
chisq.test(turn)
chisq.test(turn$Number)

head(mtbe)

mtbe <- read_xls("C:/Users/tcaal/Desktop/R/Random/MTBE (1).XLS")
tab <- table(mtbe$WellClass, mtbe$`MTBE-Detect`)
tab
windows();rowdistr(tab, comp = "between")

chisq.test(tab, correct = FALSE)
chisq.test(tab)
fisher.test(tab)
fisher.test(tab, or = 2.444649)
?chisq.test
