

require(magrittr)
require(stringr)
require(dplyr)
require(purrr)
require(sf)




#' Retrieve and Process Statistics Canada Boundary Files
#'
#' Downloads, caches, and processes Statistics Canada geographic boundary files into an \code{sf} object.
#' This function handles file path resolution, geometry validation, coordinate system normalization,
#' column renaming (e.g., \code{dguid}, \code{geometry}), and geometry simplification.
#'
#' @param ... Arguments passed to \code{cansim_obtain_geo} and \code{geo_boundry_file_name}.
#'   Common arguments include:
#'   \itemize{
#'     \item \code{boundry}: The geographic level (e.g., "pr", "cma", "ct", "da", "cd", "csd").
#'     \item \code{ref_date} or \code{ref_year}: The reference year for the data (e.g., "2021").
#'     \item \code{digital_or_cartographic}: Type of boundary file ("digital" or "cartographic").
#'     \item \code{lang}: Language of the file ("en" or "fr").
#'     \item \code{file_type}: Format of the file (e.g., "shape", "Geodatabase").
#'   }
#'
#' @returns An \code{sf} (Simple Features) spatial dataframe containing the geographic 
#'   boundaries, with standardized column names and coordinate reference systems.
#'
#' @seealso 
#'   \href{https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/boundary-limites/index2021-eng.cfm?year=21}{Statistics Canada Boundary Files Documentation}
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Basic usage for 2021 provinces
#' cansim_get_geo(boundry = "pr", ref_date = "2021")
#' 
#' # Retrieving census tracts for specific years
#' cansim_get_geo(boundry = "ct", ref_date = "2016")
#' cansim_get_geo(boundry = "ct", ref_date = "2021")
#' 
#' # Specifying file properties
#' cansim_get_geo(boundry = 'cma', digital_or_cartographic = 'digital')
#' cansim_get_geo(boundry = 'pr', file_type = 'shape')
#' }
cansim_get_geo <- function(
  ... 
){
  full_tolerance_file_name <- cansim_obtain_geo(...)
  glueDo::glue_message('Reading File `{full_tolerance_file_name}` ...')
  readr::read_rds(full_tolerance_file_name)
}




###################################
# Used by attach_geo_to_dguids
cansim_get_geo_file_name <- function(..., 
  .file_name, 
  base_data_dir = cansim_default_data_geo_dir()
){
  fs::path(base_data_dir, .file_name) |> 
    list.files(full.names = TRUE) |> 
    stringr::str_subset('\\.rds$') |>
    readr::read_rds()  |>
    select(dguid,  geometry)
}





#' Join Geometry Data to DGUIDs
#'
#' @description
#' This internal function maps a vector of Statistics Canada DGUIDs to their 
#' corresponding geospatial boundary files, fetches the geometry, and performs 
#' an inner join based on specified criteria. It handles multiple boundary 
#' sources and years automatically.
#'
#' @param dguids A character vector of DGUIDs to be joined with geometry.
#' @param ... Additional arguments passed to [cansim_decode_dguid()].
#' @param join_by_dguid Logical. Include `dguid_dguid` in the join key. Defaults to `TRUE`.
#' @param join_by_year Logical. Include `dguid_year` in the join key. Defaults to `FALSE`.
#' @param join_by_type Logical. Include `dguid_type` in the join key. Defaults to `FALSE`.
#' @param join_by_schema Logical. Include `dguid_schema` in the join key. Defaults to `FALSE`.
#' @param join_by_uid Logical. Include `dguid_uid` in the join key. Defaults to `FALSE`.
#' @param join_by_boundry_code Logical. Include `dguid_boundry_code` in the join key. Defaults to `FALSE`.
#' @param lang The language for the data ('en' or 'fr'). Defaults to [cansim_default_language()].
#' @param target_crs The Coordinate Reference System to apply to the geometry. 
#' Defaults to [cansim_default_target_crs()].
#'
#' @return A `tibble` containing the original DGUIDs, associated geometry, and 
#' metadata columns used during the merge process. Returns an empty `tibble` with 
#' geometry if no matching boundary data is found.
#'
#' @keywords internal
#' @noRd
join_into_geometry_by_dguid <- function(
      dguids, 
    ..., 
    join_by_dguid = TRUE,
    join_by_year = FALSE,
    join_by_type = FALSE,
    join_by_schema = FALSE,
    join_by_uid = FALSE,
    join_by_boundry_code= FALSE,
    lang = cansim_default_language(),
    target_crs = cansim_default_target_crs()
){




    schema_counts <-
      dguids|> 
      unique() |> 
      cansim_decode_dguid(..., lang = lang) |>
      select(-dguid, -uid) %>%
      summarise(., n = n() , .by = colnames(.))



    joins_col_nm <- c()
    remove_col_nm <-c()
    if (join_by_dguid){
      joins_col_nm <- c(joins_col_nm, 'dguid_dguid')
    } else{
      remove_col_nm <- c(remove_col_nm, 'dguid_dguid')
    }
    if (join_by_year){
      joins_col_nm <- c(joins_col_nm, 'dguid_year')
    } else{
      remove_col_nm <- c(remove_col_nm, 'dguid_year')
    }


    if (join_by_type){
      joins_col_nm <- c(joins_col_nm, 'dguid_type')
    } else{
      remove_col_nm <- c(remove_col_nm, 'dguid_type')
    }



    if (join_by_schema){
      joins_col_nm <- c(joins_col_nm, 'dguid_schema')
    } else{
      remove_col_nm <- c(remove_col_nm, 'dguid_schema')
    }


    if (join_by_uid){
      joins_col_nm <- c(joins_col_nm, 'dguid_uid')
    } else{
      remove_col_nm <- c(remove_col_nm, 'dguid_uid')
    }
    if (join_by_boundry_code){
      joins_col_nm <- c(joins_col_nm, 'dguid_boundry_code')
    } else{
      remove_col_nm <- c(remove_col_nm, 'dguid_boundry_code')
    }

    if (schema_counts |> filter(is.na(boundry_code)) |> nrow() > 0){
      glue_warning('There ware `{sum(schema_counts$n)}` records of dguid that do not seem to have an identifiable source geometry to lookup.')
    }

    
  schema_counts_to_map <- 
    schema_counts |>
    filter(!is.na(boundry_code)) |>
      count(year, boundry_code, wt = n) |>
      arrange(desc(n))
  
  if (nrow(schema_counts_to_map) == 0 ) 
  {
    ret_val <- 
      tibble(
        dguid    = character(),
        geometry = st_sfc(crs = target_crs)  # or whatever your CRS is
      )



    return(ret_val)
  }

  schema_counts_to_map |> 
      purrr::pmap_dfr(\(...){
        curr_row <- list(...)
        #curr_row <- list(boundry_code = 'cma', year = '2021')
        geo_file <- geo_boundry_file_name(boundry = curr_row$boundry_code, ref_year = curr_row$year, lang = lang)
        curr_geo <- 
          cansim_get_geo(boundry = curr_row$boundry_code, ref_year = curr_row$year, lang = lang) 
          #select(dguid, geometry) 
        #curr_geo |> as_tibble() |> filter(cmauid == '575')filter(str_detect(cmaname, 'north'))
        
        tibble(dguid = dguids) |> 
          cansim_decode_dguid_attach() |>
          select(dguid_dguid, dguid_type, dguid_year,  dguid_boundry_code, dguid_schema, dguid_uid) |>
          inner_join(
            curr_geo |> 
              cansim_decode_dguid_attach() |>
              select( - all_of(remove_col_nm))
              ,
            by = joins_col_nm,
            relationship = 'many-to-many'
          ) |>
          bind_cols(
            curr_row
          ) |>
          mutate(geo_file = geo_file)
      }) |>
      rename(dguid := dguid_dguid) |>
      distinct()
}











as_cansim_sf <- function(x, sf_column = "geometry") {
  x <- sf::st_as_sf(x, sf_column_name = sf_column)
  attr(x, "sf_column") <- "geometry"
  class(x) <- unique(c(
    "cansim_tibble",
    class(x)
  ))

  x
}







#' Attach Geospatial Data to Statistics Canada Data
#'
#' @description
#' Enriches a data frame containing Statistics Canada DGUIDs by performing a multi-pass
#' lookup to attach corresponding geospatial boundary geometries. 
#' 
#' The function attempts to resolve geometries by progressively relaxing join 
#' criteria (matching by DGUID, then by combinations of year, type, UID, and 
#' boundary code) to ensure maximum coverage of available spatial data.
#'
#' @param dat A data frame containing a column of DGUIDs.
#' @param ... ignored
#' @param dguid_col A character string specifying the name of the column containing 
#'   DGUIDs. Defaults to `'dguid'`.
#' @param target_crs A Coordinate Reference System (CRS) for the resulting geometry. 
#'   Defaults to the `cansim` package default (NAD83 / Statistics Canada Lambert).
#' @param lang The language for the data ('en' or 'fr'). Defaults to [cansim_default_language()].
#'
#' @return The original data frame (`dat`) joined with a `geometry` column. 
#'   Note: The number of rows and row order may change depending on the join 
#'   results and potential duplication in source geometries.
#' 
#' @export
#'
#' @examples
#' \dontrun{
#' # Example using Census agricultural region data
#' dat <- cansim_get("32-10-0383") |> attach_geo_to_dguids()
#' 
#' # Example using Census Metropolitan Area (CMA) data
#' dat <- cansim_get("33-10-0270") |> attach_geo_to_dguids()
#' 
#' # Check for empty geometries
#' dat |> 
#'   dplyr::mutate(is_geo_empty = sf::st_is_empty(geometry)) |> 
#'   dplyr::distinct(dguid, geometry, is_geo_empty)
#' }
#'   dat <- cansim_get('13-10-0418') |> attach_geo_to_dguids()
#'   dat <- cansim_get("11-10-0008") |> attach_geo_to_dguids() 
#'    dat <- cansim_get("14-10-0343") |> attach_geo_to_dguids()
#'   dat  <- cansim_get("98-10-0131") |> attach_geo_to_dguids()
#' dat  <- cansim_get("25-10-0063") |> attach_geo_to_dguids()
#'  dat  <- cansim_get("35-10-0235") |> attach_geo_to_dguids()
#'  dat  <- cansim_get("32-10-0383") |> attach_geo_to_dguids() #  Census agricultural region
#' dat  <- cansim_get("13-10-0972")   |> attach_geo_to_dguids() # health region
#' dat  <- cansim_get("13-10-0931")  |> attach_geo_to_dguids()  #Local health integration network (18)
#' dat  <- cansim_get("35-10-0077")  |> attach_geo_to_dguids()   #Policing district/zone
#' dat  <- cansim_get("98-10-0133")  |> attach_geo_to_dguids()  # Canada, Forward sortation area
#' dat  <- cansim_get("33-10-0270") |> attach_geo_to_dguids() # CMA
#' dat  <- cansim_get("38-10-0187")  |> attach_geo_to_dguids()
#' dat  <- cansim_get("18-10-0245") |> attach_geo_to_dguids() # Population centre
#' dat  <- cansim_get("14-10-0323") |> attach_geo_to_dguids() # Census division
#' dat  <- cansim_get("34-10-0148") |> attach_geo_to_dguids() # Census sub division
 # #'   dat |> mutate(is_geo_empty = st_is_empty(geometry)) |> distinct(dguid, geo, geometry, is_geo_empty) |> select(-geometry) |> sample_n(20)
attach_geo_to_dguids <- function(
    dat,
    ...,
    dguid_col = 'dguid',
    target_crs = cansim_default_target_crs(), # NAD83 Statistics Canada Lambert
    lang = cansim_default_language()
) {

    

  dguids_df <- dat |> 
      distinct(dguid) |>
      filter(!is.na(dguid))

  dguids_geo = join_into_geometry_by_dguid(dguids = dguids_df$dguid, join_by_dguid = TRUE)


  remaining_dguid <- dguids_df |> anti_join(dguids_geo, by = 'dguid')

  if(nrow(remaining_dguid) == 0){
    ret_val <- 
      dat |>
      left_join(dguids_geo, by = 'dguid') 
    return(ret_val)
  }



  dguids_geo2 = join_into_geometry_by_dguid(dguids = remaining_dguid$dguid, join_by_dguid = FALSE, join_by_year = TRUE, join_by_type = TRUE, join_by_uid = TRUE)

  remaining_dguid <- 
    dguids_df |>
    anti_join(dguids_geo, by = 'dguid') |>
    anti_join(dguids_geo2, by = 'dguid')

  
  if(nrow(remaining_dguid) == 0){

    ret_val <- 
    dat |>
      left_join(
        bind_rows(
          dguids_geo, 
          dguids_geo2, 
        ) |> distinct(),
        by = 'dguid'
      ) 
      return(ret_val)
  }
  dguids_geo3 = join_into_geometry_by_dguid(dguids = remaining_dguid$dguid, join_by_dguid = FALSE, join_by_schema = FALSE,  join_by_year = TRUE, join_by_type = FALSE, join_by_uid = TRUE, join_by_boundry_code = TRUE)


 remaining_dguid <- 
    dguids_df |>
    anti_join(dguids_geo, by = 'dguid') |> 
    anti_join(dguids_geo2, by = 'dguid') |>
    anti_join(dguids_geo3, by = 'dguid')

  
  if(nrow(remaining_dguid) == 0){

    ret_val <- 
    dat |>
      left_join(
        bind_rows(
          dguids_geo , 
          dguids_geo2, 
          dguids_geo3,
        ) |> distinct(),
        by = 'dguid'
      ) 
      return(ret_val)
  }

  dguids_geo4 = join_into_geometry_by_dguid(dguids = remaining_dguid$dguid, join_by_dguid = FALSE, join_by_year = FALSE, join_by_type = FALSE, join_by_uid = TRUE, join_by_boundry_code = TRUE)

 remaining_dguid <- 
    dguids_df |>
    anti_join(dguids_geo, by = 'dguid') |> 
    anti_join(dguids_geo2, by = 'dguid') |>
    anti_join(dguids_geo3, by = 'dguid')|>
    anti_join(dguids_geo4, by = 'dguid')

  
  if(nrow(remaining_dguid) == 0){

    ret_val <- 
    dat |>
      left_join(
        bind_rows(
          dguids_geo, 
          dguids_geo2, 
          dguids_geo3,
          dguids_geo4,
        ) |> distinct(),
        by = 'dguid'
      )  
      return(ret_val)
  }

  ret_val <- 
    dat |>
    left_join(
      bind_rows(
        dguids_geo , 
        dguids_geo2, 
        dguids_geo3,
        dguids_geo4,
      ) |> distinct(),
      by = 'dguid'
    ) 
  as_cansim_sf(ret_val)
}



