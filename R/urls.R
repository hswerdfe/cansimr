


require(glue)


#' cansim_data_url
#' 
#'  url of where to find the zip file the that is the data for the table
#'  there are two possible formats for the url and I am not always sure which is best so use 'cansim_data_url' and 'cansim_data_url_2'
#'
#' @param cansimTableNumber A table number
#' @param language language: Default
#' @param base_url Default
#' @param ... 
#'
#' @return a character url
#' @export
#'
#' @examples
#' @name cansim_data_url
#' @rdname  cansim_data_url
#' cansim_data_url(cansimTableNumber = c('98-10-0055', '12-34-5678'))
#' cansim_data_url_2(cansimTableNumber = c('98-10-0055', '12-34-5678'))
#' cansim_data_url(cansimTableNumber = c('98-10-0055', '12-34-5678'), language = 'fr')
#' cansim_data_url(cansimTableNumber = c('98-10-0055', '12-34-5678'), language = 'fre')
#' cansim_data_url(cansimTableNumber = c('98-10-0055', '12-34-5678'), language = 'french')
cansim_data_url <- function(
    cansimTableNumber, 
    language = cansim_default_language(), 
    base_url ='https://www150.statcan.gc.ca/n1/tbl/csv/'  ,
    #base_url ='https://www150.statcan.gc.ca/n1/fr/tbl/csv/13100418-fra.zip?st=1aYQz3UP'
    #          'https://www150.statcan.gc.ca/n1/en/tbl/csv/17100060-eng.zip?st=BhiVowlk'
    ...
){
  paste0(
    base_url, 
    cansimTableNumber |> 
      cansim_get_clean_tbl_num(),
    '-',
    clean_language3(language),
    '.zip'
  )
}



#' @rdname  cansim_data_url
cansim_data_url_2 <- function(
    cansimTableNumber, 
    language = cansim_default_language(), 
    base_url ='https://www150.statcan.gc.ca/n1/tbl/csv/'  ,
    #base_url ='https://www150.statcan.gc.ca/n1/{}/tbl/csv/13100418-fra.zip?st=1aYQz3UP'
    #          'https://www150.statcan.gc.ca/n1/en/tbl/csv/17100060-eng.zip?st=BhiVowlk'
    ...
){
  lang2 <- clean_language2(language)
  lang3 <- clean_language3(language)
  cln_tbl_nm <- cansim_get_clean_tbl_num(cansimTableNumber)
  glue::glue('https://www150.statcan.gc.ca/n1/{lang2}/tbl/csv/{cln_tbl_nm}-{lang3}.zip')
}






#' cansim_web_url
#' 
#'    URL for a human readable website about and showing the data
#'
#' @param cansimTableNumber 
#' @param base_url 
#' @param suffix 
#'
#' @return
#' @export
#'
#' @examples
#'
#' cansim_web_url('98-10-0055')
#' cansim_web_url(cansimTableNumber = '98-10-0055-02',  lang = 'french')
#' 
cansim_web_url <- function(
    cansimTableNumber, 
    base_url = "https://www150.statcan.gc.ca/t1/tbl1/{lang}/tv.action?pid={cansimTableNumber_with_suffix}&request_locale={lang}", 
    suffix = '01',
    lang = cansim_default_language()
){
  cansimTableNumber_with_suffix <- 
    paste0(cansim_clean_table_number(cansimTableNumber), suffix)
  
  lang <- if(is_english(lang)){'en'}else if (is_french(lang)){'fr'}
  #paste0(base_url, gsub("-", "", cansimTableNumber_with_suffix))
  glue::glue(base_url)
}


