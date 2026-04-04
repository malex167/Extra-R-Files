ddt %>% ggplot(aes(x = SPECIES, y = LENGTH))  + 
  geom_boxplot(aes(fill = RIVER)) + 
  geom_point(data = filter(ddt, SPECIES == "LMBASS" ), aes(col = SPECIES)) + 
  labs(title = "Dr Stewart")

ddt %>% ggplot(aes(x = LENGTH, y = WEIGHT)) +
  geom_point() +
  geom_smooth(formula = y ~ x, method = "lm", aes(col = SPECIES))
out_text <- "???"
ddt %>% mutate(MILE_type = case_when(
  MILE >=  1 & MILE <= 200 ~ "##PREVIOUS QUESTION##",
  MILE > 200 & MILE <= 300  ~ "M200-300",
  MILE > 300  ~ ">M300"
)) %>% 
  ggplot(aes(x = LENGTH, y = WEIGHT)) +
  geom_point(aes(col = MILE_type)) +
  geom_smooth(formula = y ~ x, method = "lm", aes(x = LENGTH, y = WEIGHT, col = SPECIES), inherit.aes = FALSE)  +
  
  annotate(
    geom = "label", x = 30, y = 0,
    label = out_text,
    hjust = "left", color = "red"
  ) +
  annotate(
    geom = "segment",
    x = 45, y = -100, xend = 50, yend = 260, color = "red",
    arrow = arrow(type = "closed")
  )



nycflights13::flights

flights |>
  group_by(year, month) |>
  summarize(
    any_arrived_late = sum(arr_delay > 410, na.rm = TRUE),
            .groups = "drop"
    )

flights |> 
  mutate(
    status = case_when(
      is.na(arr_delay)      ~ "cancelled",
      arr_delay < -30       ~ 1,
      arr_delay < -15       ~ "early",
      abs(arr_delay) <= 15  ~ "on time",
      arr_delay < 60        ~ "late",
      arr_delay < Inf       ~ "very late",
      ),
    .keep = "used"
    )

x <- 1:10
y <- 1:5
x*y

library(babynames)
install.packages("babynames")


babyflat <- babynames |> group_by(name) |> summarize(year = str_flatten(year, ", " ))
head(babyflat)
tail(babyflat)


babynames |> 
  group_by(year) |> 
  summarize(sum_z = sum(str_detect(name, "^Z"))) |> 
  ggplot(aes(x = year, y = sum_z)) + 
  geom_line() +
  labs(title = "Sum of baby names begining with \"Z\" by year")


babynames |>
  group_by(year) |>
  filter(str_detect(name, "^Z")) |>
  filter(year == "1920") |>
  count(year == "1920")


babynames |> 
  count(name) |> 
  mutate(
    name = str_to_lower(name),
    vowels = str_count(name, "[aeiou]"),
    consonants = str_count(name, "[^aeiou]")
  )

> babynames |> 
  +   mutate(name = str_to_lower(name)) |>
  +   filter(str_detect(name, "^(...)[aeiou]\\1$")) |>
  + select(name, sex) |> table()

head(flights)


flights |>
  group_by(year, month, day) |>
  summarize(prop_delayed = dep_delay <= 30 / mean(dep_delay ))

flights |>
  mutate(short = dep_delay <= 30, long =  arr_delay >= 180, na.rm = TRUE) |>
  group_by(year, month, day) |>
  summarize(prop_delayed = short)

flights |> 
  group_by(year, month, day) |> 
  summarize(
    proportion_delayed = mean(dep_delay <= 30, na.rm = TRUE),
    count_long_delay = sum(arr_delay >= 180, na.rm = TRUE),
    .groups = "drop"
  )


head(flights)



library(stringi)
babynames |>
  mutate(name = str_to_lower(name)) |>
  mutate(reverse = stri_reverse(name)) |>
  mutate(r = if_else(reverse == name, "match", "no match")) |>
  filter(r == "match") |>
  summarize(name = name)
