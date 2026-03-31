library(MYREAD)
library(readxl)
library(scatterplot3d)
library(psych)

ddt <- myread("DDT.xls")
head(ddt)

sampleG <- function(x = data.frame()){
  df <- data.frame(x)
  n <- length(df[1,])
  p <- length(df[,1])
  xbar <- colMeans(df)
  xbarM <- matrix(rep(xbar, p), ncol = n, byrow = TRUE)
  Xc <- df - xbarM
  lst <- invisible(list(X = df,
                 xbar = xbar,
                 Xc = Xc,
                 n = n,
                 p = p))
  structure(lst, class = "samg")
}

l <- sampleG(x = ddt[1:10,c("LENGTH","WEIGHT","DDT")])

l

print.samg <- function(x = list(), ...){
  Xc <- as.matrix(x$Xc)
  xbar <- as.matrix(x$xbar)
  first <- head(x$Xc, 3)
  last <- tail(x$Xc, 3)
  vector <- matrix(ncol = 3, nrow = x$n, byrow = TRUE)
  for (i in 1:x$n){
    data <- (Xc[,i] - xbar[i,1])[1:3]
    vector[i,1] <- data[1]
    vector[i,2] <- data[2]
    vector[i,3] <- data[3]
  }
  scatterplot3d(vector)
  R <- cor(x$X)
  lst <- invisible(list(first = first,
                        last = last,
                        theta = acos(R)))
}
p <- print.samg(x = l)
p

summary.samg <- function(x = list(), ...){
  S <- cov(x$X)
  GV <- det(S)
  TV <- tr(S)
  eig <- eigen(S)
  l <- list(Generalized_Variance = GV,
            Total_Variance = TV,
            Sample_Covariance = S,
            Eigenvalues_EigenVectors = eig)
  return(l)
}

s <- summary.samg(x = l)
s
