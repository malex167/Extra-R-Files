library(JWREAD)

df <- jwread("T8-7.DAT")
names(df) <- c("Family", "DistRD", "Cotton", "Maize", "Sorg", "Millet", "Bull", "Cattle", "Goats")
head(df)
tail(df)
R <- cor(df)
R
prcomp(df)
princomp(df)
dim(df)

e <- eigen(R)
e
prcomp(R, center = FALSE)
e$values

(e$values[1] + e$values[2] + e$values[3])/sum(e$values)
head(df)

plot(prcomp(R, center = TRUE, scale. = TRUE))
e$values

outF <- PCA(X = df, ncp = 9)
install.packages("FactoMineR")
library(FactoMineR)
summary(outF)
outF
e$values[2]/sum(e$values)


S <- cov(df)
e <- eigen(S)
e$values[1]/sum(e$values)
sum(e$values)
e$values


sf <- PCA(X = df,scale.unit = FALSE, ncp = 9,graph = TRUE)
summary(sf)
