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
  list(dfsp = dfsp, dfri = dfri , dfspri = dfspri)
}
l <- myddt(df = ddt,xsp = "CCATFISH", xri = "TRM")
head(l$dfsp)
head(l$dfri)
head(l$dfspri)

dir(pattern = ".csv")

l <- myddt(df = ddt,xsp = "CCATFISH", xri = "TRM")

l$dfri[16,]
