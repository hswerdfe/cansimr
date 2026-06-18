


#' Print method for cansim_tibble objects
#'
#' @description
#' Custom print method for objects of class `cansim_tibble` that displays 
#' CANSIM-specific metadata (such as cube title, frequency, and dimensions) 
#' before printing the underlying tibble.
#'
#' @param x An object of class `cansim_tibble`.
#' @param ... Additional arguments passed to the underlying print method.
#' 
#' @method print cansim_tibble
#' @export
print.cansim_tibble <- function(x, ...) {
  md <- attr(x, "metadata")
  lang <- attr(x, "language")
  is_fr <- is_french(lang)
  
  # 1. Header
  glue_cat("--- CANSIM Info ---\nlanguage: {lang}\n")
  
  # 2. Metadata Info
  if (is_fr) {
    glue_cat("({md$info$numero_didentification_du_produit}) -- {md$info$titre_du_cube}\n")
    glue_cat("url : {md$info$url}\nfrequence : {md$info$frequence}\n")
    glue_cat("periode : {md$info$debut_de_la_periode_de_reference} - {md$info$fin_de_la_periode_de_reference}\n")
  } else {
    glue_cat("({md$info$product_id}) {md$info$cube_title}\n")
    glue_cat("url : {md$info$url}\nfrequency : {md$info$frequency}\n")
    glue_cat("period : {md$info$start_reference_period} - {md$info$end_reference_period}\n")
  }
  
  # 3. Dimensions
  dim_nm <- if (is_fr) 'nom_de_la_dimension' else 'dimension_name'
  glue_cat("dims : {paste0(md$dimensions[[dim_nm]], collapse = ', ')}\n")
  
  # 4. DGUID Summary
  if (!is.null(attr(x, "dguid_summary"))) {
    glue_cat("\n -- dguid summary: -- \n")
    glue_cat("doc : https://www150.statcan.gc.ca/n1/pub/92f0138m/92f0138m2019001-eng.htm\n")
    print(as.data.frame(attr(x, "dguid_summary")))
  }
  
  # 5. Filters
  if (!is.null(attr(x, "filters"))) {
    glue_cat("\n -- filters -- \n")
    purrr::walk(attr(x, "filters"), ~glue_cat("{.x}\n"))
    glue_cat("\n -- end filters -- \n")
  }
  
  glue_cat("\n-- Data: -- \n")
  NextMethod()
  glue_cat("--- CANSIM Info ---\n")
}




#' Summary method for cansim_tibble objects
#'
#' @description
#' Provides a summary of the CANSIM metadata associated with a `cansim_tibble` object.
#'
#' @param object An object of class `cansim_tibble`.
#' @param ... Additional arguments passed to the underlying summary method.
#' 
#' @method summary cansim_tibble
#' @export
summary.cansim_tibble <- function(object, ...) {
  md <- attr(object, "metadata")
  lang <- attr(object, "language")
  is_fr <- is_french(lang)
  
  glue_cat("--- CANSIM Info ---\nlanguage: {lang}\n")
  
  if (is_fr) {
    glue_cat("({md$info$numero_didentification_du_produit}) -- {md$info$titre_du_cube}\n")
    glue_cat("url : {md$info$url}\nfrequence : {md$info$frequence}\n")
    glue_cat("periode : {md$info$debut_de_la_periode_de_reference} - {md$info$fin_de_la_periode_de_reference}\n")
  } else {
    glue_cat("({md$info$product_id}) {md$info$cube_title}\n")
    glue_cat("url : {md$info$url}\nfrequency : {md$info$frequency}\n")
    glue_cat("period : {md$info$start_reference_period} - {md$info$end_reference_period}\n")
  }
  
  NextMethod()
}
