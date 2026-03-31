df <- jwread("T1-3.dat")
df
mean <- apply(df, MARGIN = 2, FUN = mean)
mean
n <- length(df$V1)
cov <- cov(df) * (n - 1)/n
Sn <- matrix(cov,
             ncol = 3,
             byrow = FALSE)
Sn

cor <- cor(df)
correlation <- matrix(cor,
                      ncol = 3,
                      byrow = FALSE)
correlation


mycloud <- function(x, xbar, Sn){
  t(x - xbar) / Sn^{-1} * (x - xbar)
}

mycloud(x = df[1,],
        xbar = mean,
        Sn = Sn)

> mycloud <- function(df){
  +   n <- dim(df)[1]
  +   xbar <- colMeans(df)
  +   d <- function(x)  (n-1)/n*t(x-xbar) %*% solve(cov(df)) %*% (x-xbar)
  +  out <-  apply(df, 1, FUN = d)
  +  out
  + }
> out <- mycloud(df = T13)
> T13n <- within(T13n, D3 <- out)
> idx1 <- which.max(out)
> T13n[idx1,]
Mass SVL HLS     Zmass      D3
8 2.447  47  97 -2.327536 7.99643
> idx2 <- which.max(abs(T13n$Zmass))
> T13n[c(idx1,idx2),]
Mass  SVL HLS     Zmass       D3
8  2.447 47.0  97 -2.327536 7.996430
9 15.493 86.5 162  2.538968 7.079886
> sort(T13n$D3,index.return = TRUE)
$x
[1] 0.3449562 0.3880820 0.6930933 0.9324735 1.0186928 1.1430953 1.2866461 1.2994682 1.3747770
[10] 1.7336397 2.1059575 2.1520451 2.3861938 2.4139532 2.4401754 2.7410149 3.3759434 3.5640019
[19] 3.6848077 3.8720725 4.1415543 5.4213636 5.5296768 7.0798865 7.9964295

$ix
[1] 14 15 10 20 25  4  6  2  1  7  3 21 16 22 19 18 12 17 11 13 23  5 24  9  8