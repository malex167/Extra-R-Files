#LS8 MATH4753G
rmybeta <- function(n){
  w <- runif(n)
  x <- sqrt(w)
  h <- hist(x, plot = FALSE)
  d <- h$density
  coll <- d/max(d)
  title <- paste0("Beta(2,1), with n = ", n)
  hist(x, freq = FALSE, 
       main = title, 
       col = rgb(coll,coll^2,0))
  
  curve(dbeta(x,2,1), add = TRUE, lwd = 3, col = "Blue")
}
windows(); rmybeta(n = 10000)

