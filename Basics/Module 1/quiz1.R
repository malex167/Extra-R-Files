v <- 10:1
v[2]
r <- c(1, 2)
print(class(r))

M <- matrix(1:100, nrow = 10,ncol = 10)
M[5,6]

solar <- read.csv("SOLAR.XLS")

solar <- readxl::read_excel("SOLAR.XLS")
install.packages("readxl")

solar[2,3]
windows(); table(solar)

MTBE <- readxl::read_excel("MTBE.XLS")
MTBE
idk <-table(MTBE$WellClass, MTBE$Aquifier)
addmargins(idk)

fixd <- na.omit(MTBE)
fixd

filter <- fixd[fixd$`MTBE-Detect`== "Detect" & fixd$Distance > 2500 & fixd$Depth > 80, ]
filter
dev <- sd(filter$Distance)
dev
