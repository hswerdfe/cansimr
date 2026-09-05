
library(testthat)
library(fs)
library(tools)
library(janitor)
library(dplyr)
library(stringr)
library(glueDo)

# Source the file containing the functions
source(test_path("../../R/001_defaults.R"))
source(test_path("../../R/002_lang.R")) # is_english and is_french are in utils.R


test_that("cansim_default_dir returns the correct default data directory", {
  expect_equal(cansim_default_dir(), tools::R_user_dir("cansimr", which = "data"))
})

test_that("cansim_default_download_dir returns the correct default download directory", {
  expect_equal(cansim_default_download_dir(), fs::path(cansim_default_dir(), "download"))
})


test_that("cansim_default_language returns the correct default language", {
  expect_equal(cansim_default_language(), "english")
})

test_that("cansim_default_geo_year returns the correct default geo year", {
  expect_equal(cansim_default_geo_year(), "2021")
})

test_that("cansim_default_target_crs returns the correct default target CRS", {
  expect_equal(cansim_default_target_crs(), 3347)
})

test_that("cansim_default_boundry_level returns the correct default boundary level", {
  expect_equal(cansim_default_boundry_level(), "Provinces/territories")
})

test_that("cansim_default_geo_tolerance_meters returns the correct default geo tolerance", {
  expect_equal(cansim_default_geo_tolerance_meters(), 25)
})

test_that("cansim_default_geo_max_vertices returns the correct default max vertices", {
  expect_equal(cansim_default_geo_max_vertices(), 5000000)
})


# Tests for cansim_default_closure_maker_lang functions
test_that("cansim_default_coord_id_col returns correct values for English and French", {
  expect_equal(cansim_default_coord_id_col(language = "english"), "coordinate")
  expect_equal(cansim_default_coord_id_col(language = "french"), "coordonnees")
})

test_that("cansim_default_member_name_col returns correct values for English and French", {
  expect_equal(cansim_default_member_name_col(language = "english"), "member_name")
  expect_equal(cansim_default_member_name_col(language = "french"), "nom_du_membre")
})

test_that("cansim_default_dimension_name_col (closure) returns correct values for English and French", {
  expect_equal(cansim_default_dimension_name_col(language = "english"), "dimension_name")
  expect_equal(cansim_default_dimension_name_col(language = "french"), "nom_de_la_dimension")
})

test_that("cansim_default_mem_id_col returns correct values for English and French", {
  expect_equal(cansim_default_mem_id_col(language = "english"), "member_id")
  expect_equal(cansim_default_mem_id_col(language = "french"), "numero_didentification_du_membre")
})

test_that("cansim_default_parent_id_col returns correct values for English and French", {
  expect_equal(cansim_default_parent_id_col(language = "english"), "parent_member_id")
  expect_equal(cansim_default_parent_id_col(language = "french"), "numero_didentification_du_membre_parent")
})

test_that("cansim_default_geo_dim_name returns correct values for English and French", {
  expect_equal(cansim_default_geo_dim_name(language = "english"), "Geography")
  expect_equal(cansim_default_geo_dim_name(language = "french"), "Géographie")
})

test_that("cansim_default_dim_name_col (janitor) returns correct values for English and French", {
  expect_equal(cansim_default_dim_name_col(language = "english"), "dimension_name")
  expect_equal(cansim_default_dim_name_col(language = "french"), janitor::make_clean_names("Nom de la dimension"))
})

test_that("cansim_default_dim_id_col (janitor) returns correct values for English and French", {
  expect_equal(cansim_default_dim_id_col(language = "english"), "dimension_id")
  expect_equal(cansim_default_dim_id_col(language = "french"), janitor::make_clean_names("Numéro d'identification de la dimension"))
})

test_that("cansim_default_product_id_nm returns correct values for English and French", {
  expect_equal(cansim_default_product_id_nm(language = "english"), "product_id")
  expect_equal(cansim_default_product_id_nm(language = "french"), "numero_didentification_du_produit")
})

test_that("cansim_default_title_nm returns correct values for English and French", {
  expect_equal(cansim_default_title_nm(language = "english"), "cube_title")
  expect_equal(cansim_default_title_nm(language = "french"), janitor::make_clean_names("Titre du cube"))
})

test_that("cansim_default_ref_date returns correct values for English and French", {
  expect_equal(cansim_default_ref_date(language = "english"), "ref_date")
  expect_equal(cansim_default_ref_date(language = "french"), "periode_de_reference")
})

test_that("cansim_default_value returns correct values for English and French", {
  expect_equal(cansim_default_value(language = "english"), "value")
  expect_equal(cansim_default_value(language = "french"), "valeur")
})

test_that("cansim_default_scale_factor_nm returns correct values for English and French", {
  expect_equal(cansim_default_scale_factor_nm(language = "english"), "scalar_factor")
  expect_equal(cansim_default_scale_factor_nm(language = "french"), "facteur_scalaire")
})

test_that("cansim_default_scale_factor_id_nm returns correct values for English and French", {
  expect_equal(cansim_default_scale_factor_id_nm(language = "english"), "scalar_fscalar_idactor")
  expect_equal(cansim_default_scale_factor_id_nm(language = "french"), "identificateur_scalaire")
})

test_that("cansim_default_uom_nm returns correct values for English and French", {
  expect_equal(cansim_default_uom_nm(language = "english"), "uom")
  expect_equal(cansim_default_uom_nm(language = "french"), "unite_de_mesure")
})

test_that("cansim_default_uom_id_nm returns correct values for English and French", {
  expect_equal(cansim_default_uom_id_nm(language = "english"), "uom_id")
  expect_equal(cansim_default_uom_id_nm(language = "french"), "identificateur_dunite_de_mesure")
})

test_that("cansim_default_file_type returns correct values for English and French", {
  expect_equal(cansim_default_file_type(language = "english"), "Geography Markup Language (.gml)")
  expect_equal(cansim_default_file_type(language = "french"), "Langage de balisage géographique (.gml)")
})

test_that("cansim_default_digital_or_cartographic returns correct values for English and French", {
  expect_equal(cansim_default_digital_or_cartographic(language = "english"), "digital")
  expect_equal(cansim_default_digital_or_cartographic(language = "french"), "numérique")
})


test_that("cansim_default_data_dir (dispatch) returns correct directory for 'geo' and 'table'", {
  expect_equal(cansim_default_data_dir("geo"), cansim_default_data_geo_dir())
  expect_equal(cansim_default_data_dir("table"), cansim_default_data_table_dir())
  expect_true(is.na(cansim_default_data_dir("invalid")))
})



