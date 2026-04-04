z <- penguins |> 
  mutate(zscale = scale(bill_length_mm)[,1]) |>
  pivot_longer(
    cols = starts_with("zscale"),
    
  )



z |>
  ggplot(aes(x = bill_depth_mm, y = bill_length_mm)) +
  geom_point(data = z |>
               filter(abs(zscale) < 2),
             color = "Red") +
  geom_point(data = z |>
               filter(abs(zscale) >= 2),
             color = "Blue") + 
  ggtitle("Alex Force")