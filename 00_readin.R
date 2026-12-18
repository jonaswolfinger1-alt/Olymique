library(tidyverse)
library(janitor)
library(data.table)
library(broom)
library(stargazer)

cafe <- read_csv("https://raw.githubusercontent.com/rfordatascience/tidytuesday/main/data/2026/2026-09-08/cafe.csv")

cafe <- cafe |> 
  mutate(across(
    everything(),
    ~ifelse (.x == TRUE, cur_column(), as.character(.x))))

cafe <- cafe %>% mutate(urban = na_if(as.character(urban), "FALSE"))
cafe <- cafe %>% mutate(suburban = na_if(as.character(suburban), "FALSE"))
cafe <- cafe %>% mutate(rural = na_if(as.character(rural), "FALSE"))

cafe <- cafe |> 
  mutate(condition =
    coalesce(urban, suburban, rural)
  )

cafe <- cafe |>
  mutate(across(c(hourly_wage_gbp, price_gbp), as.numeric))


desciptives <- cafe |> 
  select(condition, hourly_wage_gbp, price_gbp) |> 
  group_by(condition) |> 
  summarize(
    across(hourly_wage_gbp:price_gbp,
           list(n = ~sum(!is.na(.x)), mean = ~mean(.x, na.rm = TRUE), sd = ~sd(.x, na.rm = TRUE), min =~min(.x, na.rm = TRUE), max=~max(.x, na.rm = TRUE)),
           .names = "{col}_{fn}")
  ) |> 
  ungroup()

##correlation
nums <- cafe %>% select(hourly_wage_gbp, price_gbp)
cor(nums, use = "pairwise.complete.obs", method = "pearson")

#scatter
plot(nums$hourly_wage_gbp, nums$price_gbp,
     main = "Lohn vs. Preis",
     xlab = "Lohn gbp",
     ylab = "Preis gbp",
     col = "darkblue",
     pch = 19)


ggplot(data = cafe,
       aes(x = hourly_wage_gbp,
           y = price_gbp,
           group = condition)) +
  geom_point(aes(color = condition)) +
  geom_smooth( formula = y~log(x), se = FALSE)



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




aov_medal <- aov(age ~ medal, data = olympics)
model1 <- summary(aov_medal)
model1_posthoc <- tidy(TukeyHSD(aov_medal))

aov_medal_sex <- aov(age ~ medal*sex, data = olympics)
model2 <- summary(aov_medal_sex)
model2_posthoc <- tidy(TukeyHSD(aov_medal_sex))
