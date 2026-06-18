




#' cansim_data_extracted_to_geo
#'
#' @param ...  passed to boundry_file_name
#' @param base_data_dir Default : cansim_default_data_geo_dir()
#'
#' @returns
#'     String that is the base location of where that geo data is extacted to locally
#'
#' @examples
#'     cansim_data_extracted_to_geo()
#' 
cansim_data_extracted_to_geo <- function(
    ..., 
    base_data_dir = cansim_default_data_geo_dir()
){
  dir <- 
    fs::path(
      base_data_dir,   
      geo_boundry_file_name(...)
    )  
  create_dir_if(dir)
}




#' cansim_downloaded_file_geo
#'
#' @param ... passed to boundry_file_name
#' @param base_download_dir 
#'
#' @returns
#'    a string that is the full local path to where this table will be or is downloaded.
#' 
#' @examples
#'   cansim_downloaded_file_geo()
#'   cansim_downloaded_file_geo(lang = 'french')
#' 
cansim_downloaded_file_geo <- function(...,
                                 base_download_dir = cansim_default_download_dir()
){
  create_dir_if(base_download_dir)
  
  
  fs::path(
    base_download_dir,   
    paste0(geo_boundry_file_name(...), '.zip')
  )
}



