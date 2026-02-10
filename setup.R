library(tidyverse)




url = "https://raw.githubusercontent.com/fivethirtyeight/data/refs/heads/master/redlining/metro-grades.csv" 

redlining = read_csv(url)


#metro_area equal to city


redlining = redlining |> 
  select(
  metro_area:holc_grade, 
  total_pop, 
  pct_white:pct_other, 
  lq_white:lq_other,
  surr_area_pct_white:surr_area_pct_other) 



write_csv(x = redlining, file = "data/redlining.csv") 



chicago = redlining |> 
  filter(str_detect(metro_area, "Chicago")) |>
  group_by(holc_grade) |> 
  summarise( 
    pct_black = mean(pct_black),
    .groups = "drop" ) |>
  mutate( holc_grade = factor(holc_grade, levels = c("A", "B", "C", "D" )) 
  )
ggplot(chicago, aes(x = holc_grade, y = pct_black, fill = holc_grade)) + 
  geom_col() +
  scale_y_continuous(labels = scales::percent) + theme_bw()