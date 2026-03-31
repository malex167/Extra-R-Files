
mat <- matrix(c(47, 1696, 85,
                1696, 141787, -441,
                85, -441, 9678), ncol = 3, byrow = TRUE)
e <- eigen(mat)
e
L1 <- e$vectors[,1] * sqrt(e$values[1])
L2 <- e$vectors[,2] * sqrt(e$values[2])
L3 <- e$vectors[,3] * sqrt(e$values[3])
L <- cbind(L1, L2, L3)
L %*% t(L)
L
library(MYREAD)
library(readxl)
ddt <- myread("DDT.xls")
df <- ddt[c("LENGTH","WEIGHT","DDT")]
R <- cor(ddt[c("LENGTH","WEIGHT","DDT")])
R
prcomp(R, center = FALSE)
eigen(R)
plot(prcomp(R, center = TRUE, scale. = TRUE))

e <- eigen(R)
e
L1 <- e$vectors[,1] * sqrt(e$values[1])
L2 <- e$vectors[,2] * sqrt(e$values[2])
L3 <- e$vectors[,3] * sqrt(e$values[3])
L <- cbind(L1, L2, L3)
h1 <- L[1,2]^2 + L[1,2]^2
h2 <- L[2,2]^2 + L[1,2]^2
h
L
h3 <- L[3,3]^2 + L[2,3]^2
S <- cov(df)
S
psi1 <- R[1,1] - h1
psi2 <- R[2,2] - h2
psi3 <- R[3,3] - h3


psi <- matrix(c(psi1, 0, 0,
                0, psi2, 0,
                0, 0, psi3), ncol = 3, byrow = TRUE)
delta <- R - (L %*% t(L) + psi)
delta
L
R
psi
L %*% t(L) + psi
R



myFPC2 <- function(sigma){
  S <- sigma
  p <- dim(S)[1]
  ve <- eigen(S)
  E <- as.matrix(ve$vectors)
  v <- as.matrix(sqrt(ve$values))
  L <- matrix(NA, nrow = p, ncol = p)
  for(i in 1:p){
    L[,i] <- E[,i] * v[i,1]
  }
  
  LLd <- L %*% t(L)
  list(S = S, LLd = LLd, L = L)
}


[1,] 0.9136709  0.01661673
[2,] 0.8972129 -0.18944750
[3,] 0.1573095  0.98399961

0.89-0.18
0.89^2 + 0.19^2
0.8972129^2 + 0.18944750^2



lambda <- matrix(c(1.96,
                   0.68,
                   0.36), ncol = 1)
e1 <- matrix(c(0.625,
               0.593,
               0.507), ncol = 1)
e <- matrix(c(0.625, -0.219, 0.749,
              0.593, -0.491, 0.843,
              0.507, 0.843, -0.177), ncol = 3, byrow = TRUE)
L <- matrix(ncol = 3, nrow = 3)

for (i in 1:3){
  L[,i] <- sqrt(lambda[1]) * e[,i]
}
L 
rho <- matrix(c(1, 0.63, 0.45,
                0.63, 1, 0.35,
                0.45, 0.35, 1), ncol = 3, byrow = TRUE)
L %*% t(L)
psi <- rho - L %*% t(L)
psi # All negative values will be zero, so:

psi <- matrix(c(0.234375, 0, 0,
                0, 0.310768, 0,
                0, 0, 0.496184), ncol = 3, byrow = TRUE)


t <- matrix(c(1, 0, 0,
              0, 1, 0,
              0, 0, 1), ncol = 3, byrow = TRUE)
psi
t
t %*% t(t)

t %*% t


e <- eigen(R)
val <- e$values
(val[1] + val[2])/sum(val)
