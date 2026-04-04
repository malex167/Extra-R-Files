robots <- myread("ROBOTS.xls")
head(robots)

wheels <- robots$Wheels
length(wheels)
wheels
dif <- wheels - 3
length(wheels[wheels > 3])
length(dif[dif > 0])
wheels[wheels > 3]


binom.test(9, 28, p = 0.5, alternative = "greater")


rock <- myread("ROCKFALL.xls")
head(rock)

rock <- rock$`REB-LENGTH`
length(rock)

length(rock[rock > 10])
binom.test(7, 13, 
           p = 0.5,
           alternative = "greater")

pet <- myread("PET.xls")

stats::wilcox.test(x = pet$OLD,
                   y = pet$NEW,
                   mu = 0,
                   paired = TRUE,
                   exact = FALSE,
                   alternative = "two.sided")

bio <- myread("BIODEG.xls")
head(bio)
library(tidyr)

yes <- bio |>
  filter(OIL == 'Yes')
no <- bio |>
  filter(OIL == "No")

stats::wilcox.test(x = no$DIOXIDE,
                   y = yes$DIOXIDE,
                   mu = 0,
                   paired = TRUE,
                   exact = FALSE)


circuits <- myread("CIRCUITS.xls")
head(circuits)
stats::wilcox.test(x = circuits$STANDARD,
                   y = circuits$HUFFMAN,
                   mu = 0,
                   paired = TRUE,
                   exact = FALSE)

wild <- myread("WILDFIRE.xls")
head(wild)
library(ggplot2)

wild |>
  ggplot(aes(x = ROLE, y = TIME)) +
  geom_point()

plot(wild$OFFICE)

cor <- myread("CORRODE.xls")
head(cor)

cor <- within(cor, {
  METAL <- factor(METAL)
  SEALER <- factor(SEALER)
})

stats::friedman.test(CORROSION ~ SEALER | METAL, cor)

omr <- myread("OMR.xls")
head(omr)

friedman.test(FORMS ~ ENVIR | MACHINE, omr)
friedman.test(FORMS ~ ENVIR, omr)
friedman.test(FORMS ~ MACHINE | ENVIR, omr)

carbon <- myread("CARBON.xls")
head(carbon)

cor.test(carbon$PilotPlant, carbon$LabFurnace, method = "spearman", exact = FALSE)

r <- rnorm(100, 0, 1)
qqnorm(r)

till <- myread("TILLRATIO.xls")
till <- within(till, {
  BOREHOLE <- factor(BOREHOLE)
})

pah <- myread("PAH.xls")
head(pah)
pah <- within(pah, {
  SITE <- factor(SITE)
  INDUSTRY <- factor(INDUSTRY)
})

df <- pah |>
  filter(INDUSTRY == 'Development')

mean(df$PAH1)
df$PAH1
standard <- c(sd(pah$PAH1[pah$INDUSTRY == 'Development']),
           sd(pah$PAH1[pah$INDUSTRY == 'IndustryA']),
           sd(pah$PAH1[pah$INDUSTRY == 'IndustryB']),
           sd(pah$PAH1[pah$INDUSTRY == 'IndustryC']))

df <- data.frame(INDUSTRY = c("Development", "IndustryA", "IndustryB", "IndustryC"),
                 PAH1 = means,
                 sd = standard)

df |>
  ggplot(aes(x = INDUSTRY, y = PAH1)) +
  ylim(0.5, 0.8) +
  geom_point(stat = "summary",
             fun = "mean",
             shape = 1,
             size = 3) +
  geom_line(aes(group = 1)) +
  geom_errorbar(aes(x = INDUSTRY,
                    ymin = PAH1-sd,
                    ymax = PAH1+sd),
                width = 0.1,
                col = 'blue') +
  ggtitle("Mean values of PAH1 by Industry with Error Bars") +
  annotate("text", x = 'Development', y = 0.5, label = "n = 7") +
  annotate("text", x = 'IndustryA', y = 0.5, label = "n = 8") +
  annotate("text", x = 'IndustryB', y = 0.5, label = "n = 5") +
  annotate("text", x = 'IndustryC', y = 0.5, label = "n = 2")














means <- c(mean(pah$PAH2[pah$INDUSTRY == 'Development']),
           mean(pah$PAH2[pah$INDUSTRY == 'IndustryA']),
           mean(pah$PAH2[pah$INDUSTRY == 'IndustryB']),
           mean(pah$PAH2[pah$INDUSTRY == 'IndustryC']))
standard <- c(sd(pah$PAH2[pah$INDUSTRY == 'Development']),
              sd(pah$PAH2[pah$INDUSTRY == 'IndustryA']),
              sd(pah$PAH2[pah$INDUSTRY == 'IndustryB']),
              sd(pah$PAH2[pah$INDUSTRY == 'IndustryC']))
df <- data.frame(INDUSTRY = c("Development", "IndustryA", "IndustryB", "IndustryC"),
                 PAH2 = means,
                 sd = standard)
df
df |>
  ggplot(aes(x = INDUSTRY, y = PAH2)) +
  ylim(0.5, 0.8) +
  geom_point(stat = "summary",
             fun = "mean",
             shape = 1,
             size = 3) +
  geom_line(aes(group = 1)) +
  geom_errorbar(aes(x = INDUSTRY,
                    ymin = PAH2-sd,
                    ymax = PAH2+sd),
                width = 0.1,
                col = 'blue') +
  ggtitle("Mean values of PAH2 by Industry with Error Bars") +
  annotate("text", x = 'Development', y = 0.5, label = "n = 7") +
  annotate("text", x = 'IndustryA', y = 0.5, label = "n = 8") +
  annotate("text", x = 'IndustryB', y = 0.5, label = "n = 5") +
  annotate("text", x = 'IndustryC', y = 0.5, label = "n = 2")
