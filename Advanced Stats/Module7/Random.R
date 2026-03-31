library(dplyr)
library(ggplot2)

propnorm <- function(df,varfact,...){
  names(df) <- varfact
  new <- df |>
    select(where(is.integer))
  n <- (dim(new)[2])
  p1p2 <- matrix(ncol = dim(new)[2],
                nrow = 2)

  Norm <- matrix(ncol = dim(new)[2],
                 nrow = 3)
  
  for (i in 1:n){
    temp <- sort(new[,i])
    q <- qnorm((1:length(temp) - 0.5)/length(temp), 0, 1)
    mu <- mean(temp)
    sig <- sd(temp)
    L1 <- mu - sig
    L2 <- mu - 2*sig
    U1 <- mu + sig
    U2 <- mu + 2*sig
    mat <- matrix(nrow = length(temp), ncol = 1)

    for (k in 1:length(temp)){
      mat[k,1] <- ifelse(temp[k] < L2 | temp[k] > U2, 3, 
                     ifelse(temp[k] >= L1 & temp[k] <= U1, 1, 2))
    }
    
      p1p2[1,i] <- length(which(mat[,1] == 1))/length(mat[,1])
      p1p2[2,i] <- length(which(mat[,1] == 1))/length(mat[,1]) + length(which(mat[,1] == 2))/length(mat[,1])
      Norm[1,i] <- ifelse(round(p1p2[1,i], 3) > 0.673 & round(p1p2[1,i], 3) < 0.693, "Norm", "NonNorm")
      Norm[2,i] <- ifelse(round(p1p2[2,i], 3) > 0.944 & round(p1p2[2,i], 3) < 0.964, "Norm", "NonNorm")
      Norm[3,i] <- ifelse(Norm[1,i] == "Norm" & Norm[2,i] == "Norm", "Both", "One or Neither")
      
      frame <- data.frame(data = temp,
                          quantile = q)
      
      plt <- frame |>
              ggplot(aes(x = data, y = quantile))
      print(plt)
  }
  
  con <- matrix(nrow = 1, ncol = dim(new)[2])
  
  for (i in 1: dim(new)[2]){
    con[,i] <- ifelse(Norm[3,i] == "Both", "Norm", "NonNorm")
  }
  list(P1_P2_Matrix = p1p2,
            Norm_Matrix = Norm,
       Conclusion = con)
  }

test <- propnorm(df = df,
         varfact = var)
test

df <- jwread("T4-6.DAT")
var <- c("Indep", "Supp", "Benev", "Conform", "Leader", "Gender", "Socio")

df[,7] <- as.factor(df[,7])
df[,6] <- as.factor(df[,6])
propnorm(df = df,
         varfact = var)

test <- c(-1, -0.1, 0.16, 0.41, 0.62, 0.8, 1.26, 1.54, 1.71, 2.3)
length(test)
qnorm((1:10 - 0.5)/10, 0, 1)



x1 <- c(1, 2, 3, 3, 4, 5, 6, 8, 9, 11)
x2 <- c(18.95, 19, 17.95, 15.54, 14, 12.95, 8.94, 7.49, 6, 3.99)
df <- matrix(data = c(x1, x2),
             ncol = 2)
S <- cov(df)
S
mu <- colMeans(df)
mu <- matrix(mu, ncol = 1)
mu
S <- as.numeric(S)
S
t(df[1,] - mu) %*% solve(S) %*% (df[1,] - mu)
statdist <- function(df){
  S <- cov(df)
  mu <- colMeans(df)
  mu <- matrix(mu, ncol = 1)
  distance <- matrix(nrow = dim(df)[2] - 1)
  for (i in 1:dim(df)[1]){
    distance[i,] <- (df[i,] - mu) %*% solve(S) %*% t(df[i,] - mu)
  }
  list(distance = distance)
}
statdist(df)
