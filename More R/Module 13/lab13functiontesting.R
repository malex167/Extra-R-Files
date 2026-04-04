plot1 <- function(df, mthd = 'loess') {
  df |>
    ggplot(aes(x = BHDiameter, y = Height)) +
    geom_point(col = 'blue') +
    geom_smooth(method = mthd, formula = 'y ~ x') +
    ggtitle("Alex Force")
}

plot2 <- function(df) {
  df2 <- df |>
    mutate(r_i = residuals(ylm), yhat = 9.14684 + 0.48147 * BHDiameter)

  df2 |>
    ggplot(aes(x = yhat, y = r_i)) +
    geom_point(col = 'blue') +
    geom_smooth(method = 'loess', formula = 'y ~ x') +
    ggtitle("Alex Force's y hat to residuals Plot")
}
