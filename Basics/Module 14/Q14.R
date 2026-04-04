y <- c(25.9661, 22.8266, 29.5663, 33.9669, 29.983, 30.5375, 23.6096, 30.096, 25.2272, 32.8789)
n <- length(y)
a <- 0.14
U <- qchisq(1-a/2, n-1)
U
Q1 <- qchisq(a/2, n-1)
Q1
?qchisq
# Sample data
y <- c(25.9661, 22.8266, 29.5663, 33.9669, 29.983, 30.5375, 23.6096, 30.096, 25.2272, 32.8789)

# Sample size and variance
n <- length(y)
S2 <- var(y)

# Confidence level
confidence_level <- 0.86

# Degrees of freedom
df <- n - 1

# Chi-square quantiles
chi_lower <- qchisq((1 - confidence_level) / 2, df)
chi_upper <- qchisq(1 - (1 - confidence_level) / 2, df)

# Confidence interval for 1/σ^2
L <- (n - 1) * S2 / chi_upper
U <- (n - 1) * S2 / chi_lower
1/L
1/U
# Display L to 4 decimal places
round(L, 4)
Q2 <- 1/(qchisq(1-a/2, n-1))
Q2

myboot <- function(x, iter = 1000, alpha = 0.05){
  n <- length(x)
  
  sam <- sample(x = x, size = iter*n,replace = TRUE )
  
  dataMat <- matrix(sam, nrow = n,ncol = iter)
  
  varr <- apply(dataMat, 2, var)
  
  quantile(varr, c(alpha/2,1-alpha/2)) # complete
}

Q3 <- myboot(y,iter =10000, alpha=0.05)
Q3
t.test(y)$conf.int
# df1=v1
#df2=v2

qf(0.05/2, 19, 29)
qf(1-0.05/2, 19,29)
library(readxl)
data <- read_excel("SENSOR.xls")
head(data)

library(dplyr)

yn <- data[-1,] %>% filter(INTRINSICS == "Yes" & PROJECTIONS == "No")
ny <- data[-1,] %>% filter(INTRINSICS == "No" & PROJECTIONS == "Yes")
yn
ny
df <- length(yn$ROTERR)-1
var1 <- var(yn$ROTERR)
var2 <- var(ny$ROTERR)
var1
var2
r <- var1/var2
r
t <- qf(1-0.1/2, df ,df , lower.tail=TRUE)
t
t*r

data1 <- read_excel("SENSOR1.xls")

library(dplyr)

yn1 <- data1[-1,] %>% filter(INTRINSICS == "Yes" & PROJECTIONS == "No")
ny1 <- data1[-1,] %>% filter(INTRINSICS == "No" & PROJECTIONS == "Yes")
yn1
ny1
df1 <- length(yn1$ROTERR)-1
var11 <- var(yn1$ROTERR)
var21 <- var(ny1$ROTERR)
var11
var21
r1 <- var11/var21
r1
n <- r1*df1/df1
n
t1 <- qf(1-0.1/2, df1 ,df1, lower.tail=TRUE)
n*t1

package(BSDA)
L <- read_excel("LICHEN.xls")
head(L)
m <- 0.009
sd <- 0.005
?z.test
z.test(L$CESIUM,conf.level=0.9,sigma.x=0.005)
t.test(L$CESIUM,conf.level=0.9)
t <- 5.579
(0.005/(0.001/t))^2

d <- read_excel("DRUGCON.xls")
head(d)
s1 <- d[d$Content & d$Site=="1",]
s2 <- d[d$Content & d$Site=="2",]

install_github('alanarnholt/BSDA')
install.packages("devtools", dependencies = TRUE)    
devtools::has_devel()
devtools::install_github('alanarnholt/BSDA')
library(BSDA)

# Parameters
alpha_prime <- 31
beta_prime <- 11

# Quantiles for the Beta distribution
L <- qbeta(0.025, alpha_prime, beta_prime)
U <- qbeta(0.975, alpha_prime, beta_prime)
L
# Display U to 4 decimal places
round(U, 4)

t.test(0.75, conf.level=0.95)
?t.test

Q5

> sens <- v$SENSOR
> names(sens)
[1] "TRIAL"       "INTRINSICS"  "PROJECTIONS"
[4] "ROTERR"      "TRANERR"    
> 
  > library(dplyr)
> 
  > ynsens <- sens[-1,] %>% filter(INTRINSICS == "Yes" & PROJECTIONS == "No")
> ynsens
# A tibble: 5 x 5
TRIAL INTRINSICS PROJECTIONS ROTERR TRANERR
<dbl> <chr>      <chr>        <dbl>   <dbl>
  1     2 Yes        No           0.032     1  
2     3 Yes        No           0.03      1.3
3     4 Yes        No           0.094     3  
4     5 Yes        No           0.046     1.5
5     6 Yes        No           0.028     1.3
> 
  > nysens <- sens[-1,] %>% filter(INTRINSICS == "No" & PROJECTIONS == "Yes")
> nysens
# A tibble: 5 x 5
TRIAL INTRINSICS PROJECTIONS ROTERR TRANERR
<dbl> <chr>      <chr>        <dbl>   <dbl>
  1     7 No         Yes           0.27    22.9
2     8 No         Yes           0.19    21  
3     9 No         Yes           0.42    34.4
4    10 No         Yes           0.57    29.8
5    11 No         Yes           0.32    17.7
> 
  > var.test(ynsens$ROTERR, nysens$ROTERR, conf.level = 0.90 )

F test to compare two variances

data:  ynsens$ROTERR and nysens$ROTERR
F = 0.035764, num df = 4, denom df = 4, p-value =0.006989
alternative hypothesis: true ratio of variances is not equal to 1
90 percent confidence interval:
  0.005598426 0.228469082
sample estimates:
  ratio of variances 
0.03576405 

Q8

> drug <- v$DRUGCON
> names(drug)
[1] "Content" "Site"   
> with(drug, boxplot(Content ~ Site, main = "Muscle Activity"))
> z <- qnorm(1-0.05/2, 0 ,1)
> n <- (z/1.5)^2*(var(drug[drug$Site == 1, 1]) + var(drug[drug$Site == 2,1]))
> 
  > ceiling(n)
Content
Content      36

Q9

> z <- qnorm(1-0.05/2)
> mp <- c(-1,1)
> 30/40 + mp*z*sqrt((30/40*10/40)/40)
[1] 0.6158104 0.8841896
