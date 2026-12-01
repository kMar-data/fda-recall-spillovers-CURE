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
