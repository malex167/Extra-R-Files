library(MYREAD)

ant <- myread("ANTIMONY.xls")

head(ant)

ant <- within(ant, {
  ANTIMONY <- factor(PctWt)
  COOLING <- factor(Method)
})
ylm <- lm(Strength ~  COOLING + ANTIMONY + COOLING:ANTIMONY, ant)
anova(ylm)

ylm2 <- lm(Strength ~ COOLING + ANTIMONY , ant)
summary(ylm2)
out2 <- s20x::summary2way(ylm2,all = TRUE)

q <- stats::qtukey(p = 0.95,
              nmeans = 2,
              df = 41)
s <- sqrt(1.960)
n <- length(ant$COOLING)

m <- aov(ylm2)
TukeyHSD(out2, conf.level = 0.95)


burn <- myread("BURNIN.xls")
head(burn)
burn <- within(burn, {
  BURNIN <- factor(BURNIN)
  INSLEVEL <- factor(INSLEVEL)
  })

ylm <- lm(FAILURES ~ BURNIN + INSLEVEL + BURNIN:INSLEVEL, burn)
m <- aov(ylm)
s20x::interactionPlots(FAILURES ~ BURNIN + INSLEVEL + BURNIN:INSLEVEL, burn)


out <- s20x::summary2way(ylm,all = TRUE)
TukeyHSD(m, conf.level = 0.95)
v <- names(mat[,1]) == "6:C-3:B"

n <- 9*(9 - 1)/2
n2 <- 3 * (3-1)/2
n * n2
9 * 9 * 3
9 * 3

n1 <- 4
n2 <- 10

n1 * (n1 - 1)/2
n2 * (n2 - 1)/2
3 * 39 * 3

4 * 51 * 4
