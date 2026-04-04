install.packages("sloop")
library(sloop)

otype(1:10)
# [1] "base"

otype(mtcars)
# [1] "S3"

mle_obj <- stats4::mle(function(x = 1) (x - 2) ^ 2)
otype(mle_obj)
# [1] "S4"

# A base object:
is.object(1:10)
#> [1] FALSE
sloop::otype(1:10)
#> [1] "base"

# An OO object
is.object(mtcars)
#> [1] TRUE
sloop::otype(mtcars)
#> [1] "S3"

attr(1:10, "class")
#> NULL

attr(mtcars, "class")
#> [1] "data.frame"

f <- factor(c("a", "b", "c"))

typeof(f)
attributes(f)

time <- strptime(c("2017-01-01", "2020-05-04 03:21"), "%Y-%m-%d")
str(time)
str(unclass(time))

ddt <- read.csv(choose.files())
ylm <- lm(LENGTH ~ WEIGHT, data = ddt)
sloop::otype(ylm)

new_difftime <- function(x = double(), units = "secs") {
  stopifnot(is.double(x))
  units <- match.arg(units, c("secs", "mins", "hours", "days", "weeks"))
  
  structure(x,
            class = "difftime",
            units = units
  )
}
new_difftime(c(1, 10, 3600), "w")
generic.class(new_difftime(c(1, 10, 3600), "w"))
sloop::ftype(summary())
?htest

x <- t.test(x = 1:10)
sloop::s3_dispatch(print(x))
?print.htest
?print.default
