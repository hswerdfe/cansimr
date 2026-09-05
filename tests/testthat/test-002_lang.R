library(testthat)
library(stringr) # For str_remove_all, str_to_lower, str_squish
library(dplyr) # For case_when, if_else

# Source the functions to be tested
source(test_path("../../R/002_lang.R"))

test_that("is_english identifies English language strings correctly", {
  expect_true(is_english("english"))
  expect_true(is_english("EN"))
  expect_true(is_english("e"))
  expect_true(is_english("   English   ")) # Test with leading/trailing spaces
  expect_true(is_english("_en_")) # Test with underscores
  expect_false(is_english("french"))
  expect_false(is_english("FR"))
  expect_false(is_english("spain"))
  expect_false(is_english(NA))
  expect_false(is_english(""))
})

test_that("is_french identifies French language strings correctly", {
  expect_true(is_french("french"))
  expect_true(is_french("FR"))
  expect_true(is_french("f"))
  expect_true(is_french("   French   ")) # Test with leading/trailing spaces
  expect_true(is_french("_fr_")) # Test with underscores
  expect_false(is_french("english"))
  expect_false(is_french("EN"))
  expect_false(is_french("germany"))
  expect_false(is_french(NA))
  expect_false(is_french(""))
})

test_that("is_same_language correctly compares two language strings", {
  expect_true(is_same_language("english", "EN"))
  expect_true(is_same_language("french", "FR"))
  expect_false(is_same_language("english", "FR"))
  expect_false(is_same_language("french", "EN"))
  expect_false(is_same_language("english", "spanish"))
  expect_false(is_same_language(NA, "EN"))
  expect_false(is_same_language("EN", NA))
  expect_false(is_same_language(NA, NA))
})

test_that("clean_language returns correct language abbreviation", {
  expect_equal(clean_language("english", 3), "eng")
  expect_equal(clean_language("EN", 3), "eng")
  expect_equal(clean_language("french", 3), "fra")
  expect_equal(clean_language("FR", 3), "fra")
  expect_equal(clean_language("english", 2), "en")
  expect_equal(clean_language("FR", 2), "fr")
  expect_equal(clean_language("english", 1), "e")
  expect_equal(clean_language("FR", 1), "f")
  expect_null(clean_language("spanish", 3)) # Expect NULL for unsupported languages
  expect_null(clean_language(NA, 3))
  expect_null(clean_language("", 3))
})

test_that("clean_language3 returns 3-char language abbreviation", {
  expect_equal(clean_language3("english"), "eng")
  expect_equal(clean_language3("french"), "fra")
  expect_null(clean_language3("spanish"))
})

test_that("clean_language2 returns 2-char language abbreviation", {
  expect_equal(clean_language2("english"), "en")
  expect_equal(clean_language2("french"), "fr")
  expect_null(clean_language2("spanish"))
})

test_that("clean_language1 returns 1-char language abbreviation", {
  expect_equal(clean_language1("english"), "e")
  expect_equal(clean_language1("french"), "f")
  expect_null(clean_language1("spanish"))
})

test_that("clean_year4 correctly converts 2-digit and 4-digit years", {
  expect_equal(clean_year4(75), 1975)
  expect_equal(clean_year4(26), 2026)
  expect_equal(clean_year4(2026), 2026)
  expect_equal(clean_year4(1926), 1926)
  expect_equal(clean_year4("75"), 1975) # Test with string input
  expect_equal(clean_year4("2026"), 2026) # Test with string input
  expect_equal(clean_year4(5), 2005) # Single digit year
  expect_true(is.na(clean_year4(19750))) # 5 digit year
  expect_true(is.na(clean_year4(NA)))
  expect_true(is.na(clean_year4("abc")))
})

test_that("clean_year2 correctly converts 2-digit and 4-digit years to 2-digit", {
  expect_equal(clean_year2(2019), 19)
  expect_equal(clean_year2(1975), 75)
  expect_equal(clean_year2(19), 19)
  expect_equal(clean_year2("2019"), 19) # Test with string input
  expect_equal(clean_year2(2026, year2_int_or_char = 'char'), "26")
  expect_equal(clean_year2(x = 6, year2_int_or_char = 'char'), "06") # Test single digit to char
  expect_equal(clean_year2(5), 5) # Single digit year
  expect_true(is.na(clean_year2(19750))) # 5 digit year
  expect_true(is.na(clean_year2(NA)))
  expect_true(is.na(clean_year2("abc")))
  expect_equal(clean_year2(1975, year2_int_or_char = 'char'), "75")
})
