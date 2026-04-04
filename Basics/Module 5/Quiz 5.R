?dbinom
dbinom(7, 20, 0.6, log = FALSE)
?pbinom
pbinom(9, 20, 0.6, lower.tail = TRUE)
pbinom(9, 20, 0.6, lower.tail = FALSE)
pbinom (44, 200, 0.20, lower.tail = FALSE)
mon <- 0.22 * 60
m <- (60^0.22)*(0.22)
m
tues <- 0.2 * 50
t <- (50^0.2)*(0.2)
wed <- 0.17 * 40
w<- (40^0.17)*(0.17)
thurs <- 0.17 *45
th <- (45^0.17)*(0.17)
fri <- 0.12 * 30
f<- (30^0.12)*(0.12)
sat <- 0.05 * 10
sa <- (10^0.05)*(0.05)
sun <- 0.07 * 12
s <- (12^0.07)*(0.07)
(m*t*w*th*f*sa*s)^2
?chisq.test

data <- matrix(c(0.22, 0.2, 0.17, 0.17, 0.12, 0.05, 0.07, 60, 50, 40, 45, 30, 10, 12), ncol = 7, byrow = TRUE)
data
chisq.test(data)

dmultinom(x= c(60, 50, 40, 45, 30, 10, 12), prob = c(0.22, 0.2, 0.17, 0.17, 0.12, 0.05, 0.07))

choose(7,4)/choose(10,4)
?dhyper
dhyper(0, 3, 7, 4)

dhyper(3, 5, 15, 3)
a <- ppois(4, 18)
b <- ppois(9, 18)
b-a


?dnbinom
dnbinom(3,1, 0.554)
dnbinom(4, 1, 0.554)
