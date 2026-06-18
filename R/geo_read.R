


library(sf)
library(dplyr)
library(glueDo)
library(digest)


# base_file_name <- geo_boundry_file_name(ref_year = 2006, boundry = 'csd')
# orig_file_name <- geo_boundry_file_name_orig(ref_year = 2006, boundry = 'csd')
# full_orig_file_name <- fs::path(cansim_default_data_geo_dir(), base_file_name, orig_file_name )
# cansim_obtain_geo(ref_year = 2006, boundry = 'csd') # Make sure the file is cached
# cansim_geo_read(full_orig_file_name = full_orig_file_name)  


# cansim_obtain_geo(ref_ ile_name = full_orig_file_name)  


#'    base_file_name <- geo_boundry_file_name(ref_year = 2006, boundry = 'Economic regions')
#'    orig_file_name <- geo_boundry_file_name_orig(ref_year = 2006, boundry = 'Economic regions')
#'    full_orig_file_name <- fs::path(cansim_default_data_geo_dir(), base_file_name, orig_file_name )
#'    cansim_obtain_geo(ref_year = 2006, boundry = 'Economic regions') # Make sure the file is cached
#'    cansim_geo_read(full_orig_file_name = full_orig_file_name)   


#'    base_file_name <- geo_boundry_file_name(ref_year = 2006, boundry = 'Provinces/territories')
#'    orig_file_name <- geo_boundry_file_name_orig(ref_year = 2006, boundry = 'Provinces/territories')
#'    full_orig_file_name <- fs::path(cansim_default_data_geo_dir(), base_file_name, orig_file_name )
#'    cansim_obtain_geo(ref_year = 2006, boundry = 'Provinces/territories') # Make sure the file is cached
#'    cansim_geo_read(full_orig_file_name = full_orig_file_name)   


#'    base_file_name <- geo_boundry_file_name(ref_year = 2006, boundry = 'cma')
#'    orig_file_name <- geo_boundry_file_name_orig(ref_year = 2006, boundry = 'cma')
#'    full_orig_file_name <- fs::path(cansim_default_data_geo_dir(), base_file_name, orig_file_name )
#'    cansim_obtain_geo(ref_year = 2006, boundry = 'cma') # Make sure the file is cached
#'    cansim_geo_read(full_orig_file_name = full_orig_file_name) |> as_tibble()  |> View()


resolve_statcan_crs <- function(sf_obj, file_path) {
  if (!is.na(sf::st_crs(sf_obj))) return(sf_obj)
  
  ext <- tolower(tools::file_ext(file_path))
  
  srs_name <- switch(ext,
    gml = extract_srs_gml(file_path),
    shp = extract_srs_prj(file_path),
    tab = extract_srs_tab(file_path),
    glue_stop("Unsupported format: {ext}")
  )
  
  lookup_and_assign(sf_obj, srs_name)
}

# --- format-specific extractors ---

extract_srs_gml <- function(path) {
  lines <- readLines(path, n = 100, warn = FALSE)
  srs_line <- grep("srsName", lines, value = TRUE)[1]
  regmatches(srs_line, regexpr('(?<=srsName=")[^"]+', srs_line, perl = TRUE))
}

extract_srs_prj <- function(path) {
  prj_path <- sub("\\.shp$", ".prj", path, ignore.case = TRUE)
  if (!file.exists(prj_path)) glue_stop("No .prj file found alongside {basename(path)}")
  prj <- paste(readLines(prj_path, warn = FALSE), collapse = " ")
  # pull the outermost projection name e.g. PROJCS["PCS_Lambert_Conformal_Conic",...]
  regmatches(prj, regexpr('(?<=PROJCS\\[")[^"]+', prj, perl = TRUE))
}

extract_srs_tab <- function(path) {
  lines <- readLines(path, n = 50, warn = FALSE)
  # MapInfo .tab stores CRS in a CoordSys line
  cs_line <- grep("(?i)CoordSys", lines, value = TRUE)[1]
  if (is.na(cs_line)) glue_stop("No CoordSys line found in {basename(path)}")
  # Return the whole line as the key — MapInfo Earth Projection codes are very stable
  trimws(cs_line)
}

# --- shared lookup + assignment ---

lookup_and_assign <- function(sf_obj, srs_name) {
  if (length(srs_name) == 0 || is.na(srs_name) || nchar(srs_name) == 0) {
    glue_stop("Could not extract CRS identifier from file")
  }
  
  known <- c(
    # GML local names
    "_PCS_Lambert_Conformal_Conic_0"        = 3347,
    "PCS_Lambert_Conformal_Conic"           = 3347,
    # SHP .prj PROJCS names
    "PCS_Lambert_Conformal_Conic"           = 3347,
    "Canada_Lambert_Conformal_Conic"        = 3347,
    "NAD_1983_Canada_Atlas_Lambert"         = 3978,
    # TAB CoordSys lines (MapInfo Earth Projection)
    'CoordSys Earth Projection 3, 74, "m", -96, 63.390675, 49, 77, 0, 0' = 3347
    # add more as encountered
  )
  
  match <- known[srs_name]
  
  if (!is.na(match)) {
    epsg <- match[[1]]
    message("Resolved '", srs_name, "' to EPSG:", epsg)
    sf::st_set_crs(sf_obj, epsg)
  } else {
    glue_stop(
      "Unknown CRS identifier: '{srs_name}'\n Add it to the lookup table if you know the EPSG code."
    )
  }
}


#' Read and Standardize Statistics Canada Geographic Files
#'
#' Reads a geographic data file from the local disk, standardizing column names 
#' (specifically `dguid`), ensuring consistent geometry column naming, and 
#' transforming the coordinate reference system (CRS) to a target format.
#'
#' @details 
#' This function performs several cleaning steps to ensure compatibility across 
#' different Statistics Canada geographic products:
#' \itemize{
#'   \item Standardizes the geometry column name to \code{geometry}.
#'   \item Converts Uid-style columns to lowercase and cleans column names.
#'   \item Ensures the existence of a \code{dguid} column, generating one from 
#'         file metadata if it is missing.
#'   \item Ensures a consistent CRS using \code{target_crs}.
#'   \item Adds a \code{geometry_hash} column for object identification.
#' }
#'
#' @param full_orig_file_name A string; the full file path to the geographic 
#' data file on the local disk.
#' @param ... Additional arguments passed to other internal methods (currently ignored).
#' @param target_crs The target CRS; defaults to 
#' \code{cansim_default_target_crs()}.
#'
#' @returns An \code{sf} (simple features) dataframe containing the standardized 
#' geometry and a \code{dguid} identifier.
#' @export
#'
#' @examples
#' \dontrun{
#' # Example 1: Reading a cached CMA boundary file
#' base_file_name <- geo_boundry_file_name(ref_year = 2011, boundry = 'cma')
#' orig_file_name <- geo_boundry_file_name_orig(ref_year = 2011, boundry = 'cma')
#' full_path <- fs::path(cansim_default_data_geo_dir(), base_file_name, orig_file_name)
#' 
#' cansim_obtain_geo(ref_year = 2011, boundry = 'cma') 
#' geo_data <- cansim_geo_read(full_orig_file_name = full_path)
#' 
#' # Example 2: Reading a specific file path
#' file_path <- "C:/data/lsru000a16g_f.gml"
#' geo_data <- cansim_geo_read(full_orig_file_name = file_path)
#' }
cansim_geo_read <- function(
  full_orig_file_name, 
  ...,
  target_crs = cansim_default_target_crs()
){
  dat <-
    full_orig_file_name |> 
    sf::st_read() |>
    resolve_statcan_crs(full_orig_file_name) |> 
    sf::st_make_valid()
  dat <-
    dat |>
    rename_with(stringr::str_to_lower, matches("Uid$")) |> 
    clean_names()

  # normalize geometry column name — older files use 'cartographicBoundary' or other names
  geom_col <- base::attr(dat, 'sf_column')
  if (geom_col != 'geometry') {
    dat <- 
      dat |>
      sf::st_sf(geometry = dat[[geom_col]]) |>
      sf::st_set_geometry(value = dat[[geom_col]]) |>
      select(-!!sym(geom_col))
  }
  
  
  dat <- 
    dat |>
      mutate(geometry_hash = map_chr(geometry, digest))


  if (('idugd' %in% (dat |> colnames()))  &   (! 'dguid' %in% (dat |> colnames()))  ){
    dat <- dat |>
      mutate(dguid = idugd)
  }
  # .geo <- dat
  # .file_nm <- full_orig_file_name |> path_file() |> path_ext_remove()
  if (! 'dguid' %in% (dat |> colnames())){
    dat <- cansim_build_dguid(.geo = dat, .file_nm = full_orig_file_name |> fs::path_file() |> fs::path_ext_remove())
  }
  dat |> 
    sf::st_transform(target_crs)
}

  
