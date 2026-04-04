test <- c(1:50)
mydescr <- function(x,k){
  i <- if (length(x) < 25){n <- 5
  } else if (length(x) < 50){n <- 10
  } else {n <- 15
  }
  
  i  
  layout_m <- matrix(c(1,2), ncol = 2)
  layout(layout_m)
  hst <- hist(x,
              col = "Blue",
              nclass = i)
  box <- boxplot(x,
                 notch = TRUE,
                 range = 3)
  return(plt)
  
}
mydescr(test,)
