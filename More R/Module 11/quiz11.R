ddt <- read.csv(choose.files())
head(ddt)

library(tidyverse)

n <- ddt |>
  filter(SPECIES == "SMBUFFALO")

l <- n$LENGTH

l
t.test(l, mu = 45, alternative = "less")
t.test(l, mu = 45, alternative = "two.sided")

library(readxl)

b <- read_xls(choose.files())

head(b)

t.test(b$BENZENE, mu = 1, alternative = "greater")

qt(0.95, 19)


library(dplyr)
library(ggplot2)

inv <- read_xls("INVQUAD.XLS")
head(inv)

fp <- function(df){
  n <- dim(df)[1]
  df2 <- dplyr::slice_sample(.data = df,n = n,replace = TRUE)
  
  with(df2, t.test(INVQUAD ~ PLANT, var.equal = TRUE)$p.value)
}

p <- replicate(10000, fp(df = inv))
reject <- ifelse(p < 0.05, 1, 0)

mean(reject)
h <- hist(p,plot = FALSE)
r <- h$density/max(h$density)
windows();hist(p, freq = FALSE, col = rgb(r,r^2, 0))#quartz() for mac
abline(v = 0.05, lwd = 2, col = "Blue")

n <- data.frame(p)
head(n)

t <- n |>
  filter(p < 0.05)
length(t)
head(t)
length(t$p)/length(p)




fp <- function(df){
  n <- dim(df)[1]
  df2 <- dplyr::slice_sample(.data = df,n = n,replace = TRUE)
  
  with(df2, t.test(INVQUAD ~ PLANT, var.equal = TRUE)$stderr)  # <- complete
}

test <- replicate(10, fp(df = inv))
test
stde <- replicate(10000, fp(df = inv))

qi <- quantile(stde, c(0.05/2, 1-0.05/2)) # <- completeh <- 
h <- hist(stde,plot = FALSE)
  r <- h$density/max(h$density)
  windows();hist(stde, freq = FALSE, col = rgb(r,r^2, 0))#quartz() for mac
  abline(v = qi, lwd = 2, col = "Blue")
qi  


mynu <- function(y1, y2){
  n1 <- length(y1)
  n2 <- length(y2)
  
  ifelse(n1 == n2, v = ((var(y1)/n1 + var(y2)/n2)^2)/(((var(y1)/n1)^2/(n1 - 1)) + ((var(y2)/n2)^2/(n2 - 1))), v = n1 + n2 - 2)
  v
}

d <- read_xls("DRUGCON.XLS")
head(d)

mynu(d$Content, d$Site)

mynu <- function(y1, y2){
  n1 <- length(y1)
  n2 <- length(y2)
  v = ((var(y1)/n1 + var(y2)/n2)^2)/(((var(y1)/n1)^2/(n1 - 1)) + ((var(y2)/n2)^2/(n2 - 1)))
  v
}
length(d$Content)
length(d$Site)


v <- read_xls("VISCOSITY.XLS")
head(v)

mun <- mean(v$`Visc-New`)
mun

mue <- mean(v$`Visc-Exp`)
mue

var.test(v$`Visc-Exp`, v$`Visc-New`)

t.test(v$`Visc-New`, v$`Visc-Exp`, var.equal = TRUE, alternative = "two.sided")$p.value
t.test(v$`Visc-New`, v$`Visc-Exp`, var.equal = FALSE, alternative = "two.sided")$p.value
t.test(v$`Visc-New`, v$`Visc-Exp`, var.equal = TRUE, alternative = "greater")$p.value
t.test(v$`Visc-New`, v$`Visc-Exp`, var.equal = FALSE, alternative = "greater")$p.value
t.test(v$`Visc-New`, v$`Visc-Exp`, var.equal = TRUE, alternative = "less")$p.value
t.test(v$`Visc-New`, v$`Visc-Exp`, var.equal = FALSE, alternative = "less")$p.value


t.test(v$`Visc-Exp`, v$`Visc-New`, var.equal = TRUE, alternative = "two.sided")$p.value


myboot <- function(iter = 10000,x,fun = "mean",alpha = 0.05,cx = 1.5,...){  #Notice where the ... is repeated in the code
  n <- length(x)   #sample size
  
  y <- sample(x, n * iter,replace = TRUE)
  rs.mat <- matrix(y,nr = n,nc = iter,byrow = TRUE)
  xstat <- apply(rs.mat,2,fun) # xstat is a vector and will have iter values in it 
  ci <- quantile(xstat,c(alpha/2,1-alpha/2))# Nice way to form a confidence interval
  # A histogram follows
  # The object para will contain the parameters used to make the histogram
  para <- hist(xstat,
               freq = FALSE,
               las = 1,
               main = paste("Histogram of Bootstrap sample statistics",
                            "\n","alpha=",alpha," iter=",iter,sep=""),
               ...)
  
  #mat will be a matrix that contains the data, this is done so that I can use apply()
  mat <- matrix(x,nr=length(x),nc=1,byrow=TRUE)
  
  #pte is the point estimate
  #This uses whatever fun is
  pte <- apply(mat,2,fun)
  abline(v=pte,lwd=3,col="Black")# Vertical line
  segments(ci[1],0,ci[2],0,lwd=4)      #Make the segment for the ci
  text(ci[1],0,paste("(",round(ci[1],2),sep=""),col="Red",cex=cx)
  text(ci[2],0,paste(round(ci[2],2),")",sep=""),col="Red",cex=cx)
  
  # plot the point estimate 1/2 way up the density
  text(pte,max(para$density)/2,round(pte,2),cex=cx)
  
  invisible(list(ci = ci,fun = fun,x = x))# Some output to use if necessary
}

m <- myboot(10000,x=v$`Visc-Exp`-v$`Visc-New`,fun="mean",alpha=0.05,xlab="mean",col="Purple",cx=1.5)
m$ci


install.packages("boot")
library(boot)

meanDiff =function(x, w){
  y1 <- mean(x[w,1])
  y2 <- mean(x[w,2])
  return(y1-y2)
}

boot(v, meanDiff, R = 10000)
v[1,2]
v[1,1]
v

t.test(v$`Visc-Exp`, v$`Visc-New`)

mynu <- function(y1,y2){
  ssq1 <- var(y1)
  ssq2 <- var(y2)
  n1 <- length(y1)
  n2 <- length(y2)
  
  e1 <- ssq1/n1
  e2 <- ssq2/n2
  
  nu <- (e1 + e2)^2/(e1^2/(n1-1) +e2^2/(n2-1))
  nu
}

v$VISCOSITY -> vis
t.test(vis$`Visc-Exp`, vis$`Visc-New`, paired = TRUE, mu = 0)
exp <- vis$`Visc-Exp`
new <- vis$`Visc-New`
d <- exp - new
out <- boot::boot(data = d,statistic = function(d, i) {mean(d[i])} , R = 10000)
boot::boot.ci(out)