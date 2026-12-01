library(dplyr)
library(fixest)
library(lubridate)
library(readr)

# Load the pageview panel
panel <- read.csv(
  "data/pageviews_panel.csv",
  stringsAsFactors = FALSE
)

panel$date <- as.Date(panel$date)
panel$event_date <- as.Date(panel$event_date)

# Prepare the matched analysis panel
source("R/prepare_panel.R")

analysis_panel_matched <- prepare_analysis_panel(panel)

# Define post-period indicators
analysis_panel_matched <- analysis_panel_matched |>
  mutate(
    PostShort = as.integer(rel_day >= 0 & rel_day <= 13),
    PostLong = as.integer(rel_day >= 14 & rel_day <= 60),
    
    Product_Short = as.integer(role == "product") * PostShort,
    Parent_Short = as.integer(role == "parent_brand") * PostShort,
    Category_Short = as.integer(role == "category") * PostShort,
    Competitor_Short = as.integer(role == "competitor") * PostShort,
    
    Product_Long = as.integer(role == "product") * PostLong,
    Parent_Long = as.integer(role == "parent_brand") * PostLong,
    Category_Long = as.integer(role == "category") * PostLong,
    Competitor_Long = as.integer(role == "competitor") * PostLong,
    week = pmax(floor(rel_day / 7),  -8)
  )

# Estimate Model A
model_A_matched <- feols(
  log_views ~
    Product_Short + Parent_Short +
    Category_Short + Competitor_Short +
    Product_Long + Parent_Long +
    Category_Long + Competitor_Long |
    python_unit + dow,
  data = analysis_panel_matched,
  cluster = ~event_id
)

etable(model_A_matched)

model_B_weekly <- feols(
  log_views ~ i(week, role, ref = -1) | python_unit + dow,
  data = analysis_panel_matched,
  cluster = ~event_id
)
python_A <- read_csv(here::here("reference", "model_A_by_role.csv")) |>
  rename(term = 1)

r_terms <- c("Product_Short", "Parent_Short", "Category_Short", "Competitor_Short",
             "Product_Long", "Parent_Long", "Category_Long", "Competitor_Long")

r_A <- tibble::tibble(
  term = c("postS_product", "postS_parent_brand", "postS_category", "postS_competitor",
           "postL_product", "postL_parent_brand", "postL_category", "postL_competitor"),
  r_coef = unname(coef(model_A_matched)[r_terms]),
  r_se = unname(se(model_A_matched)[r_terms])
)

comparison <- python_A |>
  select(term, py_coef = coef, py_se = se) |>
  left_join(r_A, by = "term") |>
  mutate(
    coef_diff = abs(py_coef - round(r_coef, 4)),
    se_diff = abs(py_se - round(r_se, 4))
  )
se_full <- se(summary(model_A_matched, vcov = ~event_id, ssc = ssc(fixef.K = "full")))
round(unname(se_full[r_terms]), 4)
print(comparison)