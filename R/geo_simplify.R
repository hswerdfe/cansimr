


library(sf)
library(dplyr)
library(glueDo)


#' Simplify Geometry of a Spatial Dataframe
#'
#' Simplifies the geometry of an `sf` object by projecting it into an 
#' intermediate meter-based CRS, applying simplification, and then 
#' transforming it to the desired target CRS.
#'
#' @param geo_df An object of class `sf`.
#' @param ... Ignored.
#' @param target_crs An integer or CRS object defining the final coordinate 
#'   reference system. Defaults to [cansim_default_target_crs()].
#' @param tolerance_meters Numeric. The simplification tolerance in meters. 
#'   If `NULL` or `NA`, the function skips simplification and only performs 
#'   the transformation to `target_crs`. Defaults to 
#'   [cansim_default_geo_tolerance_meters()].
#' @param preserveTopology Logical. If `TRUE`, ensures that the simplified 
#'   geometry does not create self-intersections or invalid holes. 
#'   Defaults to `TRUE`.
#' @param intermediate_crs The coordinate reference system used for the 
#'   simplification calculation (must be a meter-based projection). 
#'   Defaults to `3347` (NAD83 / Statistics Canada Lambert).
#'
#' @returns An `sf` object with a simplified geometry column in the 
#'   specified `target_crs`.
#'
#' @examples
#' \dontrun{
#' # Simplify a geometry with default settings
#' simple_geo <- cansim_geo_simplify(my_sf_object)
#' 
#' # Simplify with a custom tolerance
#' custom_geo <- cansim_geo_simplify(my_sf_object, tolerance_meters = 1000)
#' }
cansim_geo_simplify <- function(
  geo_df, 
  ...,
  target_crs = cansim_default_target_crs(),
  tolerance_meters = cansim_default_geo_tolerance_meters(),
  preserveTopology = TRUE,
  intermediate_crs = 3347
){
  
  if (!inherits(geo_df, "sf")) {
    glue_stop("Input 'geo_df' must be an 'sf' object.")
  } 

  # Handle cases where simplification is bypassed
  if (is.null(tolerance_meters) || is.na(tolerance_meters)) {
    return(
      geo_df |>
        sf::st_transform(target_crs)
    )
  }

  # Apply projection -> simplify -> re-projection flow
  geo_df |>
    sf::st_transform(intermediate_crs) |>
    sf::st_simplify(preserveTopology = preserveTopology, dTolerance = tolerance_meters) |>
    sf::st_transform(target_crs)
}
cansim_geo_simplify <- function(
  geo_df, 
  ...,
  target_crs = cansim_default_target_crs(), # NAD83 Statistics Canada Lambert — consistent across all census years
  tolerance_meters = cansim_default_geo_tolerance_meters(),
  preserveTopology = TRUE,
  intermediate_crs = 3347
){

  if (!inherits(geo_df, "sf")) {
    glue_stop("Input 'geo_df' must be an 'sf' object.")
  } 

  if ( is.null( tolerance_meters)  ){
    return(
      geo_df |>
        sf::st_transform(target_crs) # Transform to the final target_crs
    )
  }


  if ( is.na( tolerance_meters)  ){
    return(
      geo_df |>
        sf::st_transform(target_crs) # Transform to the final target_crs
    )
  }  

  geo_df |>
    sf::st_transform(intermediate_crs) |> # Transform to a meter-based CRS
    sf::st_simplify(preserveTopology = preserveTopology, dTolerance = tolerance_meters) |>
    sf::st_transform(target_crs) # Transform to the final target_crs
}
