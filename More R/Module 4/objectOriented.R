mynewfun <- function(x){
  if(any(is.na(x))){
    stop("NA present")
  }
  df <- data.frame(x = x, xsq = x^2)
  structure(df, class = c("havoc", "data.frame"))
}



obj <- mynewfun(x = c(1:10))
class(obj)



# print method
print.havoc <- function(df){
  graphics.off() # dangerous
  windows()
  layout(matrix(1:2, nrow = 1, ncol =2))
  boxplot(df["x"], col = "red")
  boxplot(df["xsq"], col = "blue")
  list(xsm = summary(df$x), sqrsm = summary(df$xsq))

}



#rm("print.havoc")
print(obj)

attr(obj,which = "class")



methods(generic.function = "print")

?print




library(Intro2R)

ylm <- lm(DDT ~ LENGTH + WEIGHT, ddt)
class(ylm)

summary(ylm)

methods(class = "lm")
