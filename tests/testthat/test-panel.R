library(testthat)
library(dplyr)

# Locate the project root
project_root <- normalizePath(
  file.path(testthat::test_path(), "..", "..")
)

# Temporarily switch to the project root
old_wd <- getwd()
setwd(project_root)

# Load the analysis script
source("R/run_analysis.R")

# Restore the previous working directory
setwd(old_wd)

test_that("matched panel has the expected structure", {
  
  expect_true(
    all(count(analysis_panel_matched, python_unit)$n == 121)
  )
  
  expect_equal(min(analysis_panel_matched$rel_day), -60)
  expect_equal(max(analysis_panel_matched$rel_day), 60)
  
  expect_equal(
    nrow(analysis_panel_matched),
    nrow(distinct(analysis_panel_matched, python_unit, date))
  )
  
  expect_false(any(is.na(analysis_panel_matched$views)))
  
  expect_equal(n_distinct(analysis_panel_matched$event_id), 58)
  expect_equal(n_distinct(analysis_panel_matched$python_unit), 241)
})