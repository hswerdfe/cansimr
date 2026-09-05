require(arrow)  
#require(cansim)  
require(stringr)  
require(glueDo)
require(utils)
require(arrow)





file_path_for_table_language <- function(cansimTableNumber, ..., language = cansim_default_language() ){
  glue('{cansim_clean_table_number(cansimTableNumber)}-{clean_language3(language)}')
}


#' cansim_dowloaded_file
#'  
#' 
#' @param cansimTableNumber  a table number
#' @param language defaults to cansim_default_language()
#' @param base_download_dir Defaults to  cansim_default_download_dir()
#' @param ... Not used
#'
#' @return
#'    a string that is the full local path to where this table will be or is downloaded.
#'
#' @examples
#'  cansim_dowloaded_file(cansimTableNumber = '98-10-0055')
#'  cansim_dowloaded_file(cansimTableNumber = '98-10-0055', language = 'french')
#' 
cansim_dowloaded_file <- function(
    cansimTableNumber, 
    language = cansim_default_language(), 
    base_download_dir = cansim_default_download_dir(),
    ...
){
  create_dir_if(base_download_dir)
  
  fs::path(
    base_download_dir,
    paste0(file_path_for_table_language(cansimTableNumber, language = language), ".zip")
  )
}  
  





#' cansim_data_extracted_to
#'
#' @param cansimTableNumber  a table number
#' @param language defaults to cansim_default_language()
#' @param base_data_dir Defaults to  cansim_default_data_table_dir()
#'
#' @return
#'     String that is the full local folder that the data is extracted to.
#'
#' @examples
#'     cansim_data_extracted_to(cansimTableNumber = '98-10-0055')
#'     cansim_data_extracted_to(cansimTableNumber = '98-10-0055', language = 'french')
#'   
cansim_data_extracted_to <- function(
    cansimTableNumber, 
    language = cansim_default_language(), 
    base_data_dir = cansim_default_data_table_dir(), 
    ...
){
  #glue_message('In Function `cansim_data_extracted_to` cansimTableNumber={cansimTableNumber}, language = {language}')
  dir <- 
    fs::path(
      base_data_dir,   
      file_path_for_table_language(cansimTableNumber, language = language)
    )  
  #glue_message('dir={dir}')
  create_dir_if(dir)
}


  


#' cansim_dir_to_base_file, cansim_dir_to_csv_file, cansim_dir_to_meatadata_file, cansim_dir_to_parquet_file
#' 
#' 
#' Extract base file name from CANSIM directory path
#'
#' @param full_dir A character string of the full directory path
#' @return A character string of the base file name, with trailing `-eng` or `-fra` removed
#' @examples 
#' 
#' 
#' 
cansim_dir_to_base_file <- function(full_dir){
  stringr::str_remove(
    tail(
      stringr::str_split_1(
        full_dir, '/'
      ), 
      n = 1
    ), 
    '\\-(eng|fra)$'
  )
}

cansim_dir_to_csv_file <- function(full_dir){
  paste0(
    cansim_dir_to_base_file(full_dir), 
    '.csv'
  )
}
cansim_dir_to_meatadata_file <- function(full_dir){
  paste0(
    cansim_dir_to_base_file(full_dir), 
    '_MetaData.csv'
  )
}
cansim_dir_to_parquet_file <- function(full_dir){
  paste0(
    cansim_dir_to_base_file(full_dir), 
    '.parquet'
  )
}





#' cansim_download
#' 
#'   downloads and extracts files needed, will silently override files that already exist.
#' 
#' @param cansimTableNumber 
#' @param language 
#' @param base_download_dir 
#' @param ... 
#'
#' @return
#'    a vector of files that were just downloaded and extracted.

#'
#' @examples
#'    cansim_download(cansimTableNumber = '98-10-0055')
#'    cansim_download(cansimTableNumber = '98-10-0055', language = 'french')
#'    cansim_download(cansimTableNumber = '13100418', language = 'english')
#'    cansim_download(cansimTableNumber = '13100418', language = 'fr')
cansim_download <- function(
    cansimTableNumber, 
    language = cansim_default_language(), 
    base_download_dir = cansim_default_download_dir(),
    ...
){
  #download_dir <- fs::path(base_download_dir, cansimTableNumber)
  #create_dir_if(download_dir)
  #cansimTableNumber <- '36-10-0400'
  
  glue_print('cansim_download ... cansimTableNumber={cansimTableNumber}, language = {language}')
  

  
  
  local_file <- cansim_dowloaded_file(cansimTableNumber = cansimTableNumber,language = language, ...)
  download_file <- cansim_data_url(cansimTableNumber = cansimTableNumber, language = language, ...)
  download_file_2 <- cansim_data_url_2(cansimTableNumber = cansimTableNumber, language = language, ...)
  

  # Try both URL formats, falling back to the other if the first fails
  download_success <- tryCatch({
    glueDo::glue_message('Trying URL format : {download_file}')
    local_file <- download_file_wrapper(
      url = download_file
    )
    TRUE
  }, error = function(e) {
    glueDo::glue_message('Failed to download format: {download_file}')
    FALSE
  })
  
  if (!download_success) {
    tryCatch({
      glueDo::glue_message('Trying URL format 2: {download_file_2}')
      local_file <- download_file_wrapper(
        url = download_file
      )
    }, error = function(e) {
      glueDo::glue_stop("Failed to download table {cansimTableNumber} from both URL formats.\n Last error: {conditionMessage(e)} both formats failed \n{download_file}\n{download_file_2}")
    })
  }
  full_dir <- cansim_data_extracted_to(cansimTableNumber = cansimTableNumber,language = language, ...)
  
  utils::unzip(local_file, 
        exdir = full_dir)
  
  
  file.remove(local_file)
  
  csv_file <- cansim_dir_to_csv_file(full_dir)
  
  dat <- 
    fs::path(full_dir,csv_file ) |>
    cansim_read_csv(language = language, ...)  
    
  parquet_file_name <- fs::path(full_dir, cansim_dir_to_parquet_file(full_dir))
  arrow::write_parquet(dat , parquet_file_name)
  
  file.remove(fs::path(full_dir,csv_file ))
  
  list.files(full_dir, full.names = TRUE)
}






#' cansim_drop_geo_hard_cache_all
#'
#' 
#'  Removes the harddrive cache of all table related files
#' 
#' @param cansimTableNumber 
#' @param possible_langs
#' @returns
#' @export
#' @examples
#'   cansim_drop_table_hard_cache(cansimTableNumber = '14-10-0453')
cansim_drop_table_hard_cache <- function(
    cansimTableNumber, 
    possible_langs = c('en', 'fr'),
    ...
){

 possible_langs |>
  purrr::walk(\(language){
    local_file <- cansim_dowloaded_file(cansimTableNumber = cansimTableNumber, language = language, ...)
    extracted_dir <- cansim_data_extracted_to(cansimTableNumber = cansimTableNumber, language = language)

    # Delete the local file if it exists
    if (fs::file_exists(local_file)) {
      fs::file_delete(local_file)
    }

    # Delete the directory and all contents if it exists
    if (fs::dir_exists(extracted_dir)) {
      fs::dir_delete(extracted_dir)
    }
  })

}

 