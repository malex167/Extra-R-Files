library(MYREAD)
library(readxl)
library(dplyr)
library(tidyverse)

water <- myread("WATEROIL.xls")
head(water)

water %>% select("Voltage")

sub <- water |>
  select(Voltage, Volume, Salinity, Surfactant)

head(sub)

main <- water[, -1]
head(main)

lmsub <- lm(Voltage ~ ., sub)
lmmain <- lm(Voltage ~ ., main)

anova(lmsub, lmmain)

summary(lmsub)


ylm <- lm(Voltage ~ Volume + Salinity + Surfactant, data = water[, -1])
summary(ylm)
cm <- lm(Voltage ~ Volume + Salinity + Surfactant + Volume:Salinity + Volume:Surfactant, water[, -1])
rm <- lm(Voltage ~ 1, water[, -1])

summary(cm)
summary(rm)
head(water)

step(object = cm, scope = formula(rm), direction = "backward")

step(rm, scope = formula(cm), direction = "forward")


prod <- myread("PRODQUAL.xls")
mc <- lm(QUALITY ~ TEMP + PRESSURE + TEMP:PRESSURE + I(TEMP^2) + I(PRESSURE^2), data = prod)

df <- prod[-14, ]
mc2 <- lm(QUALITY ~ TEMP + PRESSURE + TEMP:PRESSURE + I(TEMP^2) + I(PRESSURE^2), data = df)

cm <- lm(QUALITY ~ TEMP + PRESSURE + TEMP:PRESSURE + I(TEMP^2) + I(PRESSURE^2), data = df)
rm <- lm(QUALITY ~ TEMP + PRESSURE + TEMP:PRESSURE, data = df)

anova(cm, rm)
anova(rm, cm)

qf(0.95, 20, 22)
qf(0.95, 22, 20)

summary(cm)
