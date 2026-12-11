library(tidyverse)
olympics <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-08-06/olympics.csv')

olympics <- olympics |> filter(season == "Summer")

desciptives <- olympics %>%
  select(sex, age, height, weight, medal) %>%
  group_by(sex, medal) %>%
  summarize(
    across(age:weight,
           list(n = ~n(), mean = ~mean(.x, na.rm = TRUE), sd = ~sd(.x, na.rm = TRUE), min =~min(.x, na.rm = TRUE), max=~max(.x, na.rm = TRUE)),
           .names = "{col}_{fn}")
  ) %>%
  ungroup()
