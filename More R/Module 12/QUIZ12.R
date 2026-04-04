null <- function(Ho, p, n) (p - Ho)/(sqrt(Ho*(1 - Ho)/n))

null(Ho = 0.8, n = 60, p = 45/60)

qnorm(0.05/2, 0, 1)
z <- qnorm(0.05, 0, 1)
z
p <- 45/60
n <- 60
mp <- c(-1, 1)
q <- 1 - p
ci <- p + mp * z * sqrt(p*q/n)
ci

error <- read.csv("ERRORS.csv")
head(errors)

errors |>
  group_by(Inspector) |>
  summarise(var = var(Errors), n = n())

boxplot(Errors ~ Inspector, errors)

var.test(formula = Errors ~ Inspector,ratio =1,alternative = "greater", data = error)
with(errors, t.test(Errors ~ Inspector,
                    var.equal = TRUE,
                    conf.level = 0.95,
                    alternative = "two.sided"))


myvar <- function(df = error, alpha = 0.05){
  errslice1 <- df %>% filter(Inspector == "1") %>% slice_sample(n = 12, replace = TRUE)
  errslice2 <- df %>% filter(Inspector == "2") %>% slice_sample(n = 12, replace = TRUE)
  errslice <- rbind(errslice1,errslice2)
  Fstat <- var.test(Errors ~ Inspector, conf.level = 1-alpha, data = errslice )$statistic
  Fstat
}

Fstat <- replicate(2000, myvar())

h <- hist(Fstat, plot = FALSE, nclass = 40)
r <- h$density/max(h$density)
alpha <- 0.05
Fcrit <- qf(1-alpha, 11,11)
windows();hist(Fstat, freq = FALSE, col = rgb(r,r^2,0) , nclass = 40)

new <- as.data.frame(cbind(Fstat, Fcrit))
head(new)

 t <- new |>
  mutate(bigger = Fstat > Fcrit) |>
  filter(bigger == TRUE)

up <- length(t$bigger)
lower <- length(new$Fstat)

up/lower

orc <- read.csv("orchard.csv")
head(orc)

df <- orc %>% mutate(NEWCON = ifelse(CONDITION == "CLEAR" | CONDITION == "CLOUD", "CCLOUD", "FOG" ))
head(df)
with(df, var.test(RATIO ~ NEWCON))
t.test(RATIO ~ NEWCON, mu = 0, var.equal = TRUE, data = df)


t.test(RATIO ~ NEWCON, mu = 0, var.equal = TRUE, data = df, alternative = "two.sided")
