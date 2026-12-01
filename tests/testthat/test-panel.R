library(tidyverse)

panel <- read_csv(here::here("data", "pageviews_panel.csv"),
                  show_col_types = FALSE)

test_that("every article has 121 days", {
  days_per_article <- panel |>
    count(event_id, canonical_article)
  
  expect_true(all(days_per_article$n == 121))
})

test_that("rel_day runs from -60 to 60", {
  expect_equal(range(panel$rel_day), c(-60, 60))
})

test_that("no duplicate dates within an article", {
  duplicates <- panel |>
    count(event_id, canonical_article, date) |>
    filter(n > 1)
  
  expect_equal(nrow(duplicates), 0)
})

test_that("no missing views", {
  expect_equal(sum(is.na(panel$views)), 0)
  expect_equal(sum(is.na(panel$log_views)), 0)
})
