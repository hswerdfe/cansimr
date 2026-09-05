library(testthat)
library(tidyverse)
source(test_path("../../R/link_age.R"))


test_that("cansim_parse_ages correctly parses English age samples", {

  en_samples <- c(
    "-1 to 14 years", 
    "0 years (under 1 year)", 
    "100 years and older", 
    "Age at time of death, 10 to 14 years", 
    "Age 13", 
    "Alberta", 
    "All age groups", 
    "18 to 36 months",
    'under 5', 
    'Total, all ages', 
    'Total, age groups'
  )

  expected_df <- tibble::tribble(
    ~original, ~min_age, ~max_age, ~other_details, ~parsed, ~width,
    "-1 to 14 years",     -1,       14,           NA,   TRUE,     16,
    "0 years (under 1 year)",      0,        1,     "year",   TRUE,      2,
    "100 years and older",    100,       NA,           NA,   TRUE,     NA,
    "Age at time of death, 10 to 14 years",     10,       14, "Age time of death years",   TRUE,      5,
    "Age 13",     13,       13,        "Age",   TRUE,      1,
    "Alberta",     NA,       NA,    "Alberta",  FALSE,     NA,
    "All age groups",      0,       NA,           NA,   TRUE,     NA,
    "18 to 36 months",     18,       36,    "months",   TRUE,     19,
    "under 5",      0,        5,           NA,   TRUE,      6,
    "Total, all ages",      0,       NA, "Total all ages",   TRUE,     NA,
    "Total, age groups",      0,       NA,      "Total",   TRUE,     NA
  )

  result_df <- cansim_parse_ages(en_samples, lang = "en") |>
    mutate(width = max_age - min_age + 1 )

  expect_equal(result_df, expected_df)
})
