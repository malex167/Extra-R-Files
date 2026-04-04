#Jacknife
library(jackknifeR)
mymean <- function(data){
 m <- mean(data$LENGTH,na.rm = TRUE)
 sd <- sd(data$LENGTH)
 v <- c(m,sd)
 names(v) <- c("mean", "sd")
 v
}
mymean(ddt)
library(Intro2R)
out <- jackknife(statistic = mymean,d = 1,data = ddt,conf = 0.95)
out
t.test(ddt$LENGTH)$conf.int
est <- as.data.frame(out$Jackknife.samples.est)
df <- merge(est,ddt)
dim(est)
tail(df)

library(ggplot2)
g <- ggplot(data = df, aes(x = mean)) + 
  geom_histogram()
windows();g


mycoef <- function(data){
  ylm <- lm(LENGTH ~ I(WEIGHT^2) + DDT +  SPECIES + RIVER, data = data)
  cf <- coef(ylm)
  cf
}

out <- jackknife(statistic = mycoef,d = 1,data = ddt,conf = 0.95)
out



