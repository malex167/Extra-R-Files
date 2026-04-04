data <- read_excel("Q9.xlsx")
difference <- matrix(data$Night-data$Day)
t.test(difference, mu=0, conf.level=0.90)$conf.int

Q10 <- read_excel("IODINE.xlsx")

