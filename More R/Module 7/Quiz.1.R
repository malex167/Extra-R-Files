curve(dnorm(x, 10,5), xlim = c(10-5, 10+5))

mursig <- function(a , b) {
  mu <- b^(1/a)*gamma((a + 1)/a)
  sig <- sqrt(b^(2/a)*(gamma((a + 2)/a) - (gamma((a + 1)/a))^2))
  ratio <- mu / sig
  print(ratio)
}

mursig(2, 3)

moag <- readxl::read_xls(file.choose())

head(moag, 2)

library(tidyverse)
df <- moag |>
   pivot_longer(
    cols = starts_with("Horiz"),
    names_to = "Horiz", 
    values_to = "y")
head(df, 2)

df |>
  group_by(Horiz) |> 
    summarize(
       n = n(), 
      mean = mean(y), 
      sd = sd(y))

df |>
  ggplot(aes(x = y)) +
  geom_histogram(aes(fill = Horiz)) +
  scale_fill_manual(values=c("#999999", "#E69F00", "#56B4E9"))

p <- df %>% ggplot(aes(x = y, fill = Horiz)) +
  geom_boxplot() + scale_fill_manual(values=c("#999999", "#E69F00", "#56B4E9"))

p

l <- layer_data(p)
l
l$outliers[3]
max(l$outliers[3])


bargs <- list(shape1 = 3, shape2 = 5 )

b <- ggplot(data.frame(x = c(0, 1)), aes(x )) + 
                             stat_function(fun = dbeta, args = bargs , geom = "area", col = "black") 
                             
                             
                             b <- b + stat_function(fun = dbeta, args = bargs, geom = "area", fill = "yellow", alpha = 2,xlim = c(0.2,0.5)) 
                             
                             b <- b + xlab("X") + ylab("Density")
b
?beta

theta <- beta(1,1)
theta
Xtheta <- dbinom(6, 10, theta)
Xtheta
?dbinom
