Q1 <- 2
Q2 <- ((1/3))/(60)
Q2
sd <- sqrt(1/3)
sd

Q3

> a <- 1
> b <- 3
> n <- 60
> muybar <- (a+b)/2
> sigsqybar <- (b-a)^2/(12*n)
> pnorm(q = 2.5,
        +       mean = muybar, 
        +       sd = sqrt(sigsqybar)) -
  +   pnorm(q = 1.5,
            +         mean = muybar, 
            +         sd = sqrt(sigsqybar))


bsd <- sqrt(20*0.4*0.6)
bsd
Q4 <- pnorm(1.5,8,bsd,lower.tail=TRUE)
Q4
Q5 <- pbinom(1,20,0.4, lower.tail=TRUE)
Q5
chi <- (19*14.4)/9
Q6 <- pchisq(chi,19,lower.tail=FALSE)
Q6 
Q7 <- normal
Q8 <- FAL (iid)
Q9 <- FAL MONTE CARLO RESOURCE IS USED HERE

Q10
X ~ chisq(df =3)

> pchisq(3,3)
