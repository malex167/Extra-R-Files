library(tidyverse)
library(palmerpenguins)
palmerpenguins::penguins
penguins |> filter(island == "Torgersen", na.rm = TRUE)

penguins |> filter(island == "Biscoe",,species == "Adelie")
glimpse(penguins)

ggplot(data = penguins, aes(x = island, y = bill_length_mm, fill = 
                              is
                            
)) + geom_boxplot()


ggplot(penguins, aes(x = flipper_length_mm, y = body_mass_g)) +
  geom_point(aes(color = island, shape = 
                   island
                 
  ))+
facet_wrap(~species)


penguins |> n(zbilld = scale(bill_depth_mm)) |> 
ggplot(aes(x = island, y = zbilld)) + geom_boxplot(coef = 3, aes(fill = species))

p <- read.csv("C:/Users/tcaal/Desktop/R/4753/Module 1/pivLong.csv")

p |>
  pivot_longer(
    cols = starts_with("sem"),
    names_to = "Semester",
    values_drop_na = TRUE)
piv[200,3]

penguins |> 
  mutate(zbillL = scale(bill_length_mm)[,1]) |> 
  filter(abs(zbillL) < 1) |> 
  summarise(n = n(), meanL = mean(bill_length_mm), prop = n()/dim(penguins)[1])

students <- read_csv("https://pos.it/r4ds-students-csv")
head(students)
spec(students)


penguins |>
  mutate(zclass = scale(bill_length_mm)[,1]) |>
  filter(abs(zclass) >= 2)


penguins |> 
  ggplot(aes(x = bill_depth_mm, y = bill_length_mm)) +
  geom_point() +
  geom_point(data = penguins |>
               mutate(z = scale(bill_length_mm)[,1]) |>
               mutate(zclass = abs(z)) |>
               filter(zclass >= 2),
             aes(color = zclass)) + 
  ggtitle("Alex Force")


z <- penguins |> 
  mutate(zscale = scale(bill_length_mm)[,1])) |>
  mutate(main = filter(abs(zscale) < 2))) |>
  mutate(pos = filter(abs(zscale) >= 2))) |>
  

z |>
  ggplot(aes(x = bill_depth_mm, y = bill_length_mm, fill = zscale)) +
  geom_point(data = z |>
               mutate(main = filter(abs(zscale) < 2))) +
  geom_point(data = z |>
               filter(abs(zscale) >= 2),
             aes(color = zscale)) + 
  ggtitle("Alex Force")
