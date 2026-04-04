x <- list(x = 1:4, y = 0.6)
x
x[[1]]
x[[2]]
x[["x"]]

x <- c(1,2,3, NA, 5, NA)
trial <- matrix(x, 2, 3)
trial
bye <- is.na(x)
trial[!bye]
fixed <- complete.cases(trial)
fixed
trial[fixed]

x <- runif(1,0,10)
x
for(i in 1:10){
  print(i)
}
x <- c("a","b","c")
x
f <- function(num) {
  +         hello <- "Hello, world!\n"
  +         for(i in seq_len(num)) {
    + cat(hello)
+ }
  +         chars <- nchar(hello) * num
  +         chars
  + }
x <- f(2)

f <- function(num = 1) {
  +         hello <- "Hello, world!\n"
  +         for(i in seq_len(num)) {
    +                 cat(hello)
    +         }
  +         chars <- nchar(hello) * num
  +         chars
  + }
f()
