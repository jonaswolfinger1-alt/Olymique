library(tidyverse)
library(janitor)
library(data.table)

olympics <- readr::read_csv('https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2024/2024-08-06/olympics.csv')

olympics <- olympics |> filter(season == "Summer")

olympics <- olympics %>%
  mutate(medal = replace_na(medal, "NoMedal"))
olympics$medal <- factor(olympics$medal, levels = c("Gold", "Silver", "Bronze", "NoMedal"))

olympics$medal_num <- olympics$medal |> recode(
                        "Gold" = 1,
                        "Silver" = 2,
                        "Bronze" = 3,
                        "NoMedal" = 4
)

olympics <- olympics[!is.na(olympics$age), ]

desciptives <- olympics %>%
  select(sex, age, height, weight, medal) %>%
  group_by(sex, medal) %>%
  summarize(
    across(age:weight,
           list(n = ~n(), mean = ~mean(.x, na.rm = TRUE), sd = ~sd(.x, na.rm = TRUE), min =~min(.x, na.rm = TRUE), max=~max(.x, na.rm = TRUE)),
           .names = "{col}_{fn}")
  ) %>%
  ungroup()


olympics %>%
  tabyl(medal) %>%
  adorn_pct_formatting(digits = 1)


##barplot
medal_counts <- olympics %>% 
   count(medal) %>% 
   arrange(desc(n))
barplot(
   height = medal_counts$n,
   names.arg = medal_counts$medal,
   las = 2,                          
   main = "Medal Count",
   ylab = "Number of Records",
   col = c("darkorange", "purple", "cyan4", "blue"),
   cex.names = 0.9
)
##scatter
plot(nums$age, nums$medal_num,
     main = "Bill vs. Flipper Length",
     xlab = "Bill Length (mm)",
     ylab = "Flipper Length (mm)",
     col = "darkblue",
     pch = 19)

##correlation
# nums <- olympics %>% select(age, medal_num)
# cor(nums, use = "pairwise.complete.obs", method = "kendall")