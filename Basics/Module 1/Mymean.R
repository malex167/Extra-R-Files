x <- c(1:30)
sum(x)
length(x)

mymean <- function(x){
  sum(x) / length(x)
}
mymean(x=x)

set.seed(20)
y <- rnorm(30)
x <- c(y, NA)
mean(x)
?mean #na.rm = FALSE
mean(x = c(1:30, NA), na.rm = TRUE)
mymean <- function(x){
  y <- na.omit(x)
  sum(y) / length(y)
}

mymean <- function(x, na.rm = FALSE) {
  if (na.rm == TRUE) {
    y <- na.omit(x)
    sum(y) / length(y) # This is what is returned
  } else
    if (anyNA(x) == TRUE) {
      #stop("NA's preset")
      return(NA) # this is what is returned
    }
  else({
    sum(x) / length(x)
  })
}
# Compare functions
mymean(x, na.rm = FALSE)
mymean(x, na.rm = TRUE)

trm <- 1/30 # <= 0.5
mean(x, trim = trm, na.rm = TRUE) # use two options

y <- na.omit(x)
sy <- sort(y) # sorts the vector from smallest to largest value (NA's removed)
#sy
ssy <- sy[-c(1,30)] # delete the values with the given indices
sum(ssy)/(length(ssy)) # arithmetic mean

trm <- 0.312 # <= 0.5
y <- na.omit(x)


mymean <- function(x, trim = 0){
  y <- na.omit(x)
  l <- length(y)
}
mean(x, trim = trm, na.rm = TRUE) # use two options