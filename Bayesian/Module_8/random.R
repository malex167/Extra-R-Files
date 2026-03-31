list <- c(y = fire$DAMAGE, x = fire$DISTANCE)
dput(list)
install.packages("foreign")
fire$DAMAGE
df <- myread("FIREDAM.xls")
writeDatafileR(df," df.txt")
source("writeDatafileR.txt")

df <- as.list(fire)
df
capture.output(summary(df), file = "My New File.txt")
