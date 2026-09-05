require(stringr)

require(dplyr)
require(base)
require(rlang)
require(readr)
require(purrr)
require(janitor)
require(glueDo)
require(tools)
require(stringdist)
require(archive)
require(httr2)


#' create_dir_if
#' 
#' creates a directory that may or may not exist
#' @param x a string that is a directory that may or may not exist 
#'
#' @returns
#'  the directory passed in
#' @examples
#' 
create_dir_if <- function(x){
  if (!dir.exists(x)) {
    dir.create(x, recursive = TRUE, showWarnings = FALSE)
  }
  x
}

#' cansim_get_clean_tbl_num
#' 
#'  cleans a tablenumber 
#' @param cansimTableNumber a table number
#'
#' @returns
#'  returns a cleaned table number
#' @examples
#'     cansim_get_clean_tbl_num(c('98-10-0055-02', '98-10-0055-01', '98-10-0055', '98100055', 98100055))
cansim_get_clean_tbl_num <- function(cansimTableNumber){
  cansimTableNumber |> 
    stringr::str_remove_all(pattern = '-')  
}




#' cansim_read_name_value
#' 
#'  Reads in a string as a dataframe, these are working strings coppied from the bullet points here 
#'  https://www150.statcan.gc.ca/n1/pub/92-160-g/92-160-g2021002-eng.htm
#'
#' @param txt 
#' @param delim 
#' @param col_names 
#'
#' @returns
#'
#' @examples
#' 
#'     read_name_value('x - how do you say X
#'                      y - Why
#'                      z - Zee')
#' 
cansim_read_name_value <- function(
    txt, 
    delim = '-', 
    col_names = FALSE
){
  txt  |>
    base::I() |>
    readr::read_delim(delim = delim, col_names = col_names, show_col_types = FALSE) |>
    rlang::set_names(c('lvl', 'name')) |>
    dplyr::mutate_all(str_squish)
}



#' cansim_clean_table_number
#'
#' 
#' @param cansimTableNumber a vector of table numbers in various formats 
#'
#' @returns a cleaned table number without the last part that is the index of version
#' @export
#'
#' @examples
#'     cansim_clean_table_number(c('98-10-0055-02', '98-10-0055-01', '98-10-0055', '98100055', 98100055))
cansim_clean_table_number <- function(cansimTableNumber){
  
  if (is.numeric(cansimTableNumber)){
    cansimTableNumber <- as.character(cansimTableNumber)
  }
  split_tbl_nm <- 
    cansimTableNumber |>
    stringr::str_split('-')

  split_tbl_nm |> 
    purrr::map(\(.curr_tbl_nm){
      #.curr_tbl_nm <- split_tbl_nm[[1]]
      if (length(.curr_tbl_nm) == 1){
        .curr_tbl_nm
      } else if (length(.curr_tbl_nm) == 3){
        
          .curr_tbl_nm |> paste0(collapse = '')
      } else if (length(.curr_tbl_nm) == 4){
        if (.curr_tbl_nm[4] != '01'){
          glueDo::glue_warning('Trying to clean  {.curr_tbl_nm |> paste0(collapse = "-")}, but we can only get the base tables ending in 01, using {.curr_tbl_nm[0:3] |> paste0(collapse = "")}')
        }
        .curr_tbl_nm[0:3] |> paste0(collapse = '')
      }else{
        glueDo::glue_stop('error trying to clean table {.curr_tbl_nm |> paste0(collapse = "-")}')
      }

    }) |>
    unlist()
}



#' cansim_delim_default
#' 
#'    returns the default delimier for csv files
#' @param language defaults to cansim_default_language()
#'
#' @returns
#'    returns the default delimier for csv files
#' @examples
#'     cansim_delim_default()
#'     cansim_delim_default('fr') 
cansim_delim_default <- function(language = cansim_default_language()){
  if (is_english(language)){
    ','
  }else if (is_french(language)){
    ';'
  }else{
    glue_stop('Not a valid language `{language}`')
  }
}

#' cansim_read_csv
#' 
#'    Reads a CSV File, knows the delimiter.
#' @param file_name 
#' @param language Defaults to cansim_default_language()
#' @param delim  Defaults to cansim_delim_default(language)
#'
#' @returns
#'    returns a dataframe
#' @examples
#'     cansim_read_csv()
#'     cansim_read_csv('fr') 
#'     cansim_read_csv(file = 'C:/Users/SwerdfeH/AppData/Roaming/R/data/R/cansimr/data/table/38100187-eng/38100187.csv') 
cansim_read_csv <- function(
    file,
    language = cansim_default_language(),
    delim = cansim_delim_default(language), 
    ...
  ){
  readr::read_delim(
    file, 
    delim = delim, 
    guess_max = 10000, 
    col_types = readr::cols(DGUID = readr::col_character()), 
    ...) |> 
    janitor::clean_names()
}





#' lvl_from_name
#'
#'  returns the best lbl from the lookup, trys many different ways to do the lookup
#'
#' @param nm a thing to look up
#' @param lookup  a lookup table
#'
#' @returns
#'
#' @examples
#' 
#' 
#'lvl_from_name(nm = 'why',
#'lookup = cansim_read_name_value('x - how do you say X
#'y - Why
#'z - Zee')
#')
#' 
lvl_from_name <- function(
  nm, 
  lookup, 
  min_lookup_string_sim = cansim_default_min_lookup_string_sim()){


  if ( nrow(lookup) == 0 ){
    glue_stop('Trying to lookup `{nm}` in lvl_from_name function but there are now records in the lookup dataframe')
  }

  # exact match on lvl (as-is)
  if (nm %in% lookup$lvl){
    return(nm)
  }
  
  nm_clean <- str_remove(nm, '_+$')
  lookup_clean <- lookup |> mutate(lvl_clean = str_remove(lvl, '_+$'))
  

  # exact match on cleaned lvl (e.g. 'ct' matches 'ct_')
  tmp <- lookup_clean |> filter(nm_clean == lvl_clean)
  if (nrow(tmp) == 1) return(tmp$lvl)

  # exact match on name
  tmp <- lookup |> filter(nm == name)
  if (nrow(tmp) == 1) return(tmp$lvl)

  # detect nm in name
  tmp <- lookup |> filter(str_detect(string = name, pattern = nm))
  if (nrow(tmp) == 1) return(tmp$lvl)

  # detect nm in name with underscores as spaces
  tmp <- lookup |>
    mutate(name = str_replace_all(name, ' ', '_')) |>
    filter(str_detect(string = name, pattern = nm))
  if (nrow(tmp) == 1) return(tmp$lvl)

  # fuzzy fallback
  tmp <- lookup |>
    mutate(sim = stringdist::stringsim(name, nm, method = 'jw')) |>
    filter(sim >= min_lookup_string_sim ) |>
    slice_max(order_by = sim, n = 1, with_ties = FALSE)
  

  if ( nrow(tmp) == 0 ){
    glue_stop('Trying to lookup `{nm}` in lvl_from_name but there were no records found that match')
  }

  glue_message('Could not find exact match for `{nm}`, closest match is `{tmp$name}` with simmilarity  `{tmp$sim}`, returning `{tmp$lvl}`') 
  glue_message('Displaying lookup list now  ---- {lookup}')
  
  tmp$lvl
}



#' is_zip_file
#'
#'  
#'
#' @param full_file_name a file name
#'
#' @returns
#'   boolean if is a zip file.
#' @examples
is_zip_file <- function(full_file_name){
  # ZIP files always start with the magic bytes "PK" (hex 50 4B)
  first_bytes <- readBin(full_file_name, raw(), n = 2)
  return (identical(first_bytes, as.raw(c(0x50, 0x4B))))
}


#' download_file_wrapper
#'
#'  wrapper around download.file
#'
#' @param url 
#' @param local_dir default cansim_default_download_dir()
#' @param zip_name default zip_name = basename(url)
#' @param mode passed to download.file
#' @param ... passed to download.file
#' 
#' 
#' @returns
#'   boolean if is a zip file.
#' @examples
download_file_wrapper <- function(
    url, 
    local_dir = cansim_default_download_dir(),
    zip_name = basename(url),
    timeout = cansim_default_timeout_full(),         
    connect_timeout = cansim_default_timeout_connect(),
    progress = interactive(),
    ...
){
  create_dir_if(local_dir)
  full_local_file <- fs::path(local_dir, zip_name)
  
  req <- httr2::request(url) |>
    httr2::req_timeout(timeout) |> 
    httr2::req_options(connecttimeout = connect_timeout)
  
  if (progress) {
    req <- req |> httr2::req_progress(type = "down")
  }
  
  req |> httr2::req_perform(path = full_local_file, ...)
  
  full_local_file
}
 



# download_file_wrapper <- function(
#   url, 
#   local_dir = cansim_default_download_dir(),
#   zip_name = basename(url),
#   mode = "wb" , 
#   ...
# ){
  
  
#   create_dir_if(local_dir)
#   full_local_file <- fs::path(local_dir, zip_name)
#   download.file(url = url, 
#                 destfile = full_local_file, 
#                 mode = mode, 
#               ...)
  
#   full_local_file
# }







cansim_default_download_dir()
#' unzip_wrapper
#'
#'  wrapper around unzip
#'
#' @param zipfile  passed to unzip
#' @param exdir passed to unzip
#' @param ... passed to unzip
#' 
#' 
#' @returns
#'   boolean if is a zip file.
#' @examples
unzip_wrapper <- function(zipfile, exdir, ...){
    unzip(full_local_file, 
        exdir = extract_dir, 
      ...)
}



#' download_extract_zip, download_extract_zip_geo, download_extract_zip_table
#'
#'  wrapper around unzip
#'
#' @param url  passed to unzip
#' @param local_dir
#' @param zip_name
#' @param mode
#' @param geo_or_table
#' @param base_data_dir
#' @param ... passed to unzip
#' 
#' 
#' @returns
#'   boolean if is a zip file.
#' @examples
download_extract_zip <- function(
  url, 
  local_dir = cansim_default_download_dir(),
  zip_name = basename(url),
  mode = "wb" , 
  geo_or_table = 'geo' ,
  base_data_dir = cansim_default_data_dir(geo_or_table) 
){
    full_local_file <- download_file_wrapper(url = url, local_dir = local_dir, mode = mode)
    
    if ( ! is_zip_file(full_local_file)  ) {
      file.remove(full_local_file)
      glue_stop("Downloaded file `{full_local_file}` is not a ZIP file. this might be an error. some combinations of parameters are not possible.")
    }
      
    file_name <- basename(full_local_file)
    base_file_name <- tools::file_path_sans_ext(file_name)
    extract_dir <- fs::path(base_data_dir, base_file_name)
    archive::archive_extract(archive = full_local_file, dir = extract_dir)
    #unzip(zipfile = full_local_file, exdir = extract_dir)
    file.remove(full_local_file)
    fs::dir_ls(extract_dir, full.names = TRUE, recursive = TRUE)
}


download_extract_zip_geo <- function(...) {
  # This ensures 'geo' is used regardless of what is in '...'
  download_extract_zip(geo_or_table = "geo", ...)
}



download_extract_zip_table <- function(...) {
  # This ensures 'geo' is used regardless of what is in '...'
  download_extract_zip(geo_or_table = "table", ...)
}





#' insert_slashes
#'
#'  basic utility do not export
#'  
#' @param x 
#'
#' @returns
#'
#' @examples
#'    insert_slashes(123456)
#'    insert_slashes("1234567") 
insert_slashes <- function(x) {
  gsub("(.{2})(?=.)", "\\1/", x, perl = TRUE)
}




resample <- function(x, ...) x[sample.int(length(x), ...)]