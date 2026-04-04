gal <- readxl::read_xls("GALAXY2.XLS")

#Part A:
A1775 <- gal$VELOCITY
classn <- function(x){
  if (length(x) < 25){n <- 5
  } else if (length(x) < 50){n <- 10
  } else {n <- 15
  }
}

library(dplyr)
total <- gal %>% filter(A1775 <= 21000)  gal %>% filter(A1775 > 21000)
total
galA <- A1775[A1775 <= 21000]
galB <- A1775[A1775 > 21000]
range1 <- 1.5*IQR(galA)
range2 <- 1.5*IQR(galB)
layout_m <- matrix(c(1,2), ncol = 2)
layout(layout_m)
box1 <- boxplot(gal %>% filter(A1775 <= 21000),
                main = "A1775A",
                col = "Blue",
                notch = TRUE , 
                range = 1.5*IQR(gal %>% filter(A1775 <= 21000)),
                bg = "Red",
                pch = 21,
                ylab = "Velocity km/s")

box2 <- boxplot((gal %>% filter(A1775 > 21000)),
                main = "A1775B",
                col = "Red",
                range = 1.5*IQR(gal %>% filter(A1775 > 21000)),
                bg = "Blue",
                pch = 21,
                ylab = "Velocity km/s")
