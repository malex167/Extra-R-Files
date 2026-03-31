# Example 4.14 & Example 4.15

# Stiffness of boards: shock wave, vibrating, and static tests

tbl <- PROJECT2AFORCEMATH5793::T4_3
head(tbl)

PROJECT2AFORCEMATH5793::DistCalc(tbl[,-5])

PROJECT2AFORCEMATH5793::NormCheck(tbl)

# Example 8.3

# 5 socioeconomic variables for Madison, Wisconsin:
# total population, profession, employment, government employment, medium home value.

df <- PROJECT2AFORCEMATH5793::T8_5
head(df)

PROJECT2AFORCEMATH5793::myPrinComp(df = df,
                                   mat = "S")

PROJECT2AFORCEMATH5793::myPrinComp(df = df,
                                   mat = "R")

# Example 9.4

# 5 variables for banks: JP Morgan, Citibank, and Wells Fargo, Royal Dutch Shell and ExxonMobil

df <- PROJECT2AFORCEMATH5793::T8_4
head(df)

PROJECT2AFORCEMATH5793::myFA(df = df,
                             factors = 2,
                             rotation = "none")

# Example 12.13

iris <- PROJECT2AFORCEMATH5793::iris
head(iris)

PROJECT2AFORCEMATH5793::Clust(df = iris[,1:4], k = 2, G = NULL, what = "classification")

Clust(df = iris[,1:4], k = 2, G = NULL, what = "uncertainty")

PROJECT2AFORCEMATH5793::shinycluster()
