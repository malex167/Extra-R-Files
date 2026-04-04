library(readxl)
library(ggplot2)
im <- read_xls("IMPELLER.xls")
n <- sum(im$DEFECTIVE)

onewayTable <- function(tab, alpha, ...) {
  
  mp <- c(-1, 1)
  z <- qnorm(1 - alpha/2, n - 1)
  bonz <- qnorm(1 - (alpha/length(tab))/2, n - 1)
  p_i <- tab[1:length(tab)]/n
  comb <- combn(tab,2)
  comb_i <- matrix(comb[1:length(comb)]/n, nrow = 2)
  
  ci_cell <- matrix(nrow = length(tab), ncol = 2)
  ci_bon <- matrix(nrow = length(tab), ncol = 2)
  pair <- matrix(nrow = length(comb_i[1,]))
  ci_diff <- matrix(nrow = length(pair), ncol = 2)
  
  for (i in 1:length(comb_i[1,])){
    pair[i,] <- comb_i[1, i] - comb_i[2, i]
  }
  
  for (i in 1:length(p_i)){
    ci_cell[i,] <- p_i[i] +  mp * z * sqrt(p_i[i] * (1 - p_i[i])/n)
  }
  
  for (i in 1:length(p_i)){
    ci_bon[i,] <- pair[i] +  mp * bonz * sqrt((comb_i[1, i] * (1 - comb_i[1, i]) + comb_i[2, i] * (1 - comb_i[2, i]) + 2 * comb_i[1, i] * comb_i[2, i])/n)
  }
  
  for (i in 1:length(pair)){
    ci_diff[i,] <- pair[i] + mp * z * sqrt((comb_i[1, i] * (1 - comb_i[1, i]) + comb_i[2, i] * (1 - comb_i[2, i]) + 2 * comb_i[1, i] * comb_i[2, i])/n)
  }
  
  h <- hist(tab, plot = FALSE)
  r <- h$density/max(h$density)
  
  plt <- im |>
    ggplot(aes(x = LINE, y = DEFECTIVE)) +
    geom_bar(stat = "identity", fill = rgb(r^2, 0, r), ...) +
    geom_errorbar(aes(ymin = DEFECTIVE + ci_bon[,1], ymax = DEFECTIVE + ci_bon[,2], col = rgb(r^2, 0, r)), show.legend = FALSE) +
    ggtitle("Barplot of defective values per line with Bonferonni intervals") +
    xlab("Line") +
    ylab("n Value")
  
  print(plt)
  
  list(p_i = p_i, ci_cell = ci_cell, pair_difference = pair, combinations = comb_i, ci_difference = ci_diff, ci_bonferonni = ci_bon)
}

onewayTable(im$DEFECTIVE, alpha = 0.05)
