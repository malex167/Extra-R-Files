gal <- readxl::read_xls("GALAXY2.XLS")

#Part A:
A1775 <- gal$VELOCITY
classn <- function(x){
  if (length(x) < 25){n <- 5
} else if (length(x) < 50){n <- 10
} else {n <- 15
}
}
hst <- hist(A1775,
            nclass = classn(A1775))

#Part B: The histogram shows 2 distinct distributions where the lower value centralized around 1900 and the higher one centralized below 23000.
#This supports the double cluster theory because 2 distinct velocity distributions are observed indicating 2 distinct sources of varying light velocities coming from A1775.

#Part C:
?boxplot

galA <- A1775[A1775 <= 21000]
galB <- A1775[A1775 > 21000]
summary(galA)
summary(galB)
layout_m <- matrix(c(1,2), ncol = 2)
layout(layout_m)
box1 <- boxplot(galA,
            main = "A1775A",
            col = "Blue",
            notch = TRUE , 
            range = 1.5,
            bg = "Red",
            pch = 21,
            ylab = "Velocity km/s")

box2 <- boxplot(galB,
            main = "A1775B",
            col = "Red",
            range = 1.5,
            bg = "Blue",
            pch = 21,
            ylab = "Velocity km/s")

#Question 4: A velocity of 20,000 would fall within cluster A since cluster B doesn't have any values below 21,000.
summary(gal)
Q5 <- mean(A1775) + c(-1,1)*sd(A1775)
Q5
intv <- A1775[A1775  > Q5[1] & A1775 < Q5[2]]
intv
length(intv)
