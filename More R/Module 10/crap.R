myboot <- function(x){
  xs <- sample(x = x,size = length(x),replace = TRUE)
  mean <- do.call(what = mean, list(x = xs))
  var <- do.call(what = var, list(x = xs))
  sd <- do.call(what = sd, list(x = xs))
  IQR <- do.call(what = IQR, list(x = xs))
  list(mean = mean, var = var, sd = sd, IQR = IQR)
}
n <- replicate(10, expr = myboot(L))
n
hist(n)
myboot(L, mean)
xs <- matrix(replicate(10, expr = myboot(L)), ncol = 4, byrow = TRUE)
colnames(xs) <- c("mean", "var", "sd", "IQR")
xs <- data.frame(xs)
xs
ci <- quantile(as.numeric(xs[,1]), c(0.05/2, 1-0.05/2))
list(xs = xs,ci = ci)
class(x)
class(as.numeric(x[1:10]))
shinyApp(ui = ui, server = server)


xs <- replicate(iter(), expr = myboot(L)$fun)

myboot <- function(x){
  xs <- sample(x = x,size = length(x),replace = TRUE)
  do.call(what = mean, list(x = xs))
  do.call(what = var, list(x = xs))
  do.call(what = sd, list(x = xs))
  do.call(what = IQR, list(x = xs))
}
myboot(L)

myboot <- function(x, fun){
  xs <- sample(x = x,size = length(x),replace = TRUE)
  do.call(what = fun, list(x = xs)) # How does this work?
}

myboot(L, c("mean","var","sd", "IQR"))
c("mean","var","sd", "IQR")

myboot <- function(x){
  xs <- sample(x = x,size = length(x),replace = TRUE)
  mean <- lapply(xs, mean)
  var <- lapply(xs, var)
  sd <- lapply(xs, sd)
  IQR <- lapply(xs, IQR)
  list(mean = mean, var = var, sd = sd, IQR = IQR)
}
t <- myboot(L)
t$mean




xs <- replicate(iter(), expr = myboot(L))