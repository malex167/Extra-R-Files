ddt <- read.csv("DDT.csv")
head(ddt)
?table
ddt
t <- table(ddt$SPECIES == "CCATFISH" & ddt$RIVER == "TRM")
t
class(ddt$SPECIES)

#no, is not a categorical variable

class(ddt$LENGTH)
is.factor(ddt$SPECIES)
#yes, is quantitative variable

s <- table(ddt$SPECIES)
s
#CATFISH has the most extreme DDT outlier
CAT <- ddt[ddt$SPECIES == "CCATFISH" & ddt$DDT, ]
CAT
boxplot(CAT$DDT, range = 3)
BASS <- ddt[ddt$SPECIES == "LMBASS" & ddt$DDT, ]
BASS
boxplot(BASS$DDT, range = 3)
BUFF <- ddt[ddt$SPECIES == "SMBUFFALO" & ddt$DDT, ]
BUFF
boxplot(BUFF$DDT, range = 3)

?scale()

idk <- scale(ddt$DDT ,center = TRUE, scale = TRUE)[, 1]
head(idk)
DDT <- ddt$DDT
DDT
boxplot(idk, range = 3)
# example given L[abs(z) >=2 & abs(z) <= 3 ]
z <- cbind(idk, DDT)
z

summary(z)

which(idk > 3)
which(idk < -3)
#spot 105 has a z value of 3.411 and a DDT of 360, 115 has a z of 10.933 and DDT 1100
#Q6: Empirical rule not applicable
install.packages("tidyverse")
library(Intro2R)
library(dplyr)
test <- windows();hist(ddt$WEIGHT, main = "Histogram of Weight", xlab = "WEIGHT")
test
W <- ddt$WEIGHT
meanW <- mean(ddt$WEIGHT)
meanW
sdM <- sd(ddt$WEIGHT)
intv <- meanW +c(-2, 2)*sdM
intv
inside <- W[W  > intv[1] & W < intv[2]]
inside
length(inside) / length(W)
#Q7 - 0.9722 fall in this interval
v <- readxl::read_excel("WORKHRS.XLS")
head(v)
hrs <- v$HOURS
hrs
boxplot(hrs, range = 3)
length <- length(hrs)
length
library(Intro2R)
library(dplyr)
work <- hrs %>% mutate(Z = (HOURS - mean(HOURS))/sd(HOURS))
head(work)


Z <- (hrs - mean(hrs))/sd(hrs)
Z

hrs[abs(Z) >= 2 & abs(Z) <= 3]
k <- 2
int <- mean(hrs) + c(-1,1)*k*sd(hrs)
int
summary(hrs)
130.2 - 109
?boxplot

x <- c(1,1,1,1,2,2,2,5)
summary(x)
range <- 1.5*IQR(x)
range

fatal <- readxl::read_excel("FATAL.xls")
summary(fatal$Fatalities)
IQR(fatal$Fatalities)
