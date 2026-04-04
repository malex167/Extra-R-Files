install.packages("Intro2R")
library(dplyr)
ddt <- read.csv("C:/Users/tcaal/Desktop/R/DDT.csv")
head(ddt)
library(tidyverse)

df1 <- ddt[ddt$LENGTH > 43,]
#same as
df2 <- ddt |> filter(LENGTH > 43)
df1 == df2

sd <- ddt |> summarise(SD = sd(LENGTH))
sd
df3 <- ddt |> mutate(PROP = LENGTH * WEIGHT, .before = 1)
head(df3)

df4 <- ddt |>
  group_by(SPECIES) |>
  summarise(n = n(), meanL = mean(LENGTH))

head(df4)
df4


df2 |> ggplot(aes(x = LENGTH, y = WEIGHT)) + 
  geom_point(position = "jitter")
