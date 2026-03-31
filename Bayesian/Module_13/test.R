data(paint, package = "LAB13AFORCEDSA5403")
head(paint)
library(tidyr)
myDataFrame <- paint |>
  pivot_longer(cols = c("PAINT1", "PAINT2", "PAINT3"),
               names_to = "PAINT",
               values_to = "VALUES")
myDataFrame <- as.data.frame(myDataFrame)

yName <- "VALUES"
xName <- "PAINT"

contrasts = list( 
  list( c("PAINT1") , c("PAINT2") , compVal=0.0 , ROPE=c(-1,1) ) ,
  list( c("PAINT1") , c("PAINT3") , compVal=0.0 , ROPE=c(-1,1) ) ,
  list( c("PAINT2") , c("PAINT3") , compVal=0.0 , ROPE=c(-1,1) ) 
)

LAB13AFORCEDSA5403::bayesPaint(paint = myDataFrame,
                               xName = xName,
                               yName = yName,
                               contrast = contrasts)

data(gas, package = "LAB13AFORCEDSA5403")
head(gas)

myDataFrame <- gas
xName <- "ENGINE"
yName <- "HEATRATE"

contrasts <- list(
  list(c("Traditional"), c("Advanced"), compVal = 0, ROPE = c(-1,1)), 
  list(c("Traditional"), c("Aeroderiv"), compVal = 0, ROPE = c(-1,1)), 
  list(c("Aeroderiv"), c("Advanced"), compVal = 0, ROPE = c(-1,1))
)

LAB13AFORCEDSA5403::bayesGas(gas = myDataFrame,
                             xname = xName,
                             yname = yName,
                             contrast = contrasts)

