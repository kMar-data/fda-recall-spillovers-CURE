library(tidyverse)
#load panel
panel <- read_csv(here::here("data","pageviews_panel.csv"))
glimpse(panel)
dim(panel)

#confirm number of articles and days per article
panel |>
  count(event_id, canonical_article) |>
  count(n)
#Confirm range of relative day
range(panel$rel_day)

# Create model variables
panel <- panel |>
  mutate(
    unit = interaction(event_id, canonical_article, drop = TRUE),
    dow = lubridate::wday(date, label = TRUE, week_start = 1),
    PostShort = as.integer(rel_day >= 0 & rel_day <= 13),
    PostLong = as.integer(rel_day >= 14 & rel_day <= 60)
  )

# Check the new columns
glimpse(panel)
