ddt <- read.csv("DDT.csv")
myddt <- function(df, xsp, xri){
  dfsp <- df[ddt$SPECIES == xsp, ]
  dfri <- df[ddt$RIVER == xri, ]
  dfspri <- df[ddt$SPECIES == xsp & ddt$RIVER == xri, ]
  boxplot(dfsp$LENGTH, main = xsp, col = "Blue", bg = "Red", pch = 21)
  write.csv(x = dfsp, 
            file = "dfsp.csv",
            row.names = FALSE)
  write.csv(x = dfri, 
            file = "dfri.csv",
            row.names = FALSE)
  write.csv(x = dfspri, 
            file = "dfspri.csv",
            row.names = FALSE)
}
myddt(df = ddt, xsp = "CCATFISH", xri = "TRM")

l <- myddt(df = ddt,xsp = "CCATFISH", xri = "TRM")

head(l$dfsp)



ddt <- read.csv("DDT.csv")

myddt <- function(df, xsp, xri){
  dfsp <- df[ddt$SPECIES == xsp, ]
  dfri <- df[ddt$RIVER == xri, ]
  dfspri <- df[ddt$SPECIES == xsp & ddt$RIVER == xri, ]
  boxplot(dfsp$LENGTH, main = xsp, col = "Blue", bg = "Red", pch = 21)
  write.csv(x = dfsp, 
            file = "dfsp.csv",
            row.names = FALSE)
  write.csv(x = dfri, 
            file = "dfri.csv",
            row.names = FALSE)
  write.csv(x = dfspri, 
            file = "dfspri.csv",
            row.names = FALSE)
  dfsp <- df[ddt$SPECIES == xsp, ]
  dfri <- df[ddt$RIVER == xri, ]
  dfspri <- df[ddt$SPECIES == xsp & ddt$RIVER == xri, ]
}
l <- myddt(df = ddt,xsp = "CCATFISH", xri = "TRM")
print(l)
head(l$dfsp)
head(l$dfri)
head(l$dfspri)
dir(pattern = ".csv")
