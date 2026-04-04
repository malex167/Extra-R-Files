library(MYREAD)
library(ggplot2)
#Question1

train <- myread("TRAINWAIT.xls")
head(train)
v <- train$WAITVOL
cor(v, v^2)
cor(train$WAITVOL, (train$WAITVOL)^2)
#Question2
df <- train |>
  mutate(volsqr = WAITVOL^2,
         u = scale(WAITVOL)[,1],
         usqr = u^2)
u <- scale(v)
cor(u, u^2)
#Question3

ylm <- lm(DISTANCE ~ u + usqr, data = df)
summary(ylm)
plt <- df |>
  ggplot(aes(x = u, y = DISTANCE)) +
  geom_point() +
  geom_smooth(method = "lm", formula = y ~ x + I(x^2))
plt


#Question 4

bid <- myread("BIDMAINT.xls")
head(bid)

ylm <- lm(COST ~ STATE, data = bid)
mat <- model.matrix(ylm)
mat

dfnew <- bid |>
  select(STATE, COST) |>
  mutate(STATE_ = factor(STATE, levels = c("Kentucky", "Kansas", "Texas")))

ylm2 <- lm(COST ~ STATE_, dfnew)
summary(ylm2)
confint(ylm2)

tx <- bid |>
  select(STATE, COST) |>
  mutate(STATE_ = factor(STATE, levels = c("Texas", "Kansas", "Kentucky")))

ylm3 <- lm(COST ~ STATE_, tx)
confint(ylm3)

#Question 7

lead <- myread("LEADMOSS.xls")
head(lead)

ylm <- lm(LEAD ~ ELEVATION + SLOPE + ELEVATION*SLOPE, lead)
summary(ylm)

y <- function(x1, x2) 2.384866 + 0.001809 * x1 + 3.201458 - 0.001326 * x1

0.001809 - 0.001326

e <- lead$ELEVATION
cor(e, e^2)
