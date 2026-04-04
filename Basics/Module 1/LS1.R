list.files()
ddt <- read.csv("DDT.csv")
head(ddt)
river <- ddt$RIVER
river
table(river)
tab <- table(river)
tab
windows();barplot(tab, col = 1:4)#col changes visuals like color, windows produces a window

x <- 1:10
y <- 2*x

matrix(data = 1:10, nrow = 2, ncol = 5, byrow = TRUE)
matrix(data = 1:10, nrow = 2, ncol = 5, byrow = FALSE)
?matrix #? to learn about a function

h <- hist(ddt$LENGTH, plot = FALSE)
h
windows();plot(h, col = rgb(ratio, ratio^2, 0))
ratio <- h$density/max(h$density)
ratio

ddt[1,2]
ddt[1,]
ddt[,2]
df1 <- ddt[ddt$SPECIES == "CCATFISH",]
df2 <- ddt[ddt$SPECIES == "CCATFISH" & ddt$LENGTH > 50,]
df2

mean(ddt$LENGTH)
mean(ddt$RIVER)
ddt$LENGTH
head(ddt)
df3 <- with(ddt, ddt[RIVER == "TRM" & WEIGHT > 2300,])
df3

X <- matrix(data = ddt, nrow = ddt$LENGTH, ncol = ddt$WEIGHT)
Y <- matrix(data, ddt, ncol = ddt$WEIGHT)


X <- cbind(ddt$LENGTH, ddt$WEIGHT)
Y <- cbind(ddt$DDT)
X
Y
part1 <- solve(t(X) %*% X)
part1
part2 <- (t(X) %*% Y)
part2
B <- part2 / part1

part2 * part1

(t(X) * Y) * solve(t(X) %*% X)
part2 / part1 
part2 * part1
part1 * part2
part1/ part2
part2 / part1

part1 %*% part2
TSS <- sum((ddt$LENGTH - mean(ddt$LENGTH))^2)
TSS
table(ddt)
table <- table(ddt$LENGTH)
table

list.files()
ddt <- read.csv("DDT.csv")
head(ddt)
