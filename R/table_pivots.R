

require(stringr)
require(tidyselect)
require(dplyr)
require(purrr)
require(janitor)


#'   dat <- cansim_get(cansimTableNumber = '98-10-0055')
cansim_table_needs_pivot <- function(x, symbol_prefix = 'symbol_') {
  col_nms <- 
    if (is.data.frame(x)) {
      x |> colnames()
    } else if (is.character(x)) {
      x
    }  
  symbol_idx <- which(stringr::str_detect(col_nms, paste0('^', symbol_prefix, '\\d+$')))
  
  if (length(symbol_idx) <= 1) return(FALSE)
  
  # Check they strictly alternate: each symbol col is preceded by a non-symbol col
  pre_idx <- symbol_idx - 1
  pre_cols <- col_nms[pre_idx]
  
  all(!stringr::str_detect(pre_cols, paste0('^', symbol_prefix)))
}






cansim_pivot_guess_prefix_name <- function(x, symbol_prefix = 'symbol') {
  col_nms <- if (is.data.frame(x)) colnames(x) else x
  
  symbol_idx <- which(stringr::str_detect(col_nms, paste0('^', symbol_prefix, '_\\d+$')))
  if (length(symbol_idx) == 0) return('')
  
  # Value cols immediately precede each symbol col
  
  col_nms[symbol_idx]
  value_cols <- col_nms[symbol_idx - 1]
  
  # Each value col ends in _<number> — strip that to get the prefix candidates
  # e.g. "religion_25_buddhist_2" -> "religion_25_buddhist_"
  # then LCP of those gives "religion_25_"
  stripped <- stringr::str_remove(value_cols, '_\\d+$')  # remove trailing _N
  # now strip the unique descriptor to find the shared prefix
  # LCP of stripped names
  chars <- stringr::str_split(stripped, '')
  lcp <- function(a, b) {
    chars_a <- stringr::str_split(a, '')[[1]]
    chars_b <- stringr::str_split(b, '')[[1]]
    n <- min(length(chars_a), length(chars_b))
    match <- which(chars_a[1:n] != chars_b[1:n])[1]
    prefix_len <- if (is.na(match)) n else match - 1
    substr(a, 1, prefix_len)
  }

  lcp_raw <- Reduce(lcp, stripped)


  # lcp_len ends at the last shared character — we want to keep through the last '_'
  #lcp_raw <- base::substr(stripped[[1]], 1, lcp_len)
  
  # Trim to last '_' so we don't get a partial word
  stringr::str_extract(lcp_raw, '^.*_')
}







#' cansim_pivot_value_symbols
#' 
#'  assumes that the columns are in the order
#'      <<many other columns>> , value_x, symbol_1, value_y, symbol_2, value_z,symbol_3....
#'      returns dataframe that is longer and like this
#'       <<many other columns>>, value_, symbol_, value_type
#'       this is most useful for a lot of the census based tables that are doing this weird wider thing like 
#'       '98-10-0354'
#'     
#'       
#' @param x  Dataframe
#' @param col_prefix 
#' @param symbol_prefix 
#' @param col_type_suffix 
#'
#' @returns
#' @export
#'
#' @examples
#'    cansim_get('98-10-0354') |> cansim_pivot_value_symbols(col_prefix = 'religion_25_')
#'    cansim_get('98-10-0353') |> cansim_pivot_value_symbols(col_prefix = 'religion_25_')
#'    needs_pivot(cansim_get('98-10-0353') )
#'    cansim_get('98-10-0353') |> colnames()
#'    cansim_get('98-10-0641') |> colnames()
#'    cansim_get('98-10-0656') |> colnames()
#'    cansim_get('98-10-0353') |> cansim_pivot_value_symbols()
#'    cansim_get('98-10-0656') |> cansim_pivot_value_symbols(col_prefix = 'labour_force_status_3a_')
#'    cansim_get('98-10-0641') |> cansim_pivot_value_symbols(col_prefix = 'census_year_4_')
#'    cansim_get('98-10-0641') |> cansim_pivot_value_symbols()
#'   
cansim_pivot_value_symbols <- function(x , 
                                symbol_prefix = 'symbol',
                                col_prefix = cansim_pivot_guess_prefix_name(x, symbol_prefix),
                                col_type_suffix = '_type'
){
  #col_prefix <- 'age_16_'
  #cansim_get('98-10-0353') |> colnames()
  col_pattern = paste0('^' , col_prefix)
  symbol_pattern = paste0('^' , symbol_prefix)
  
  suffix_names <-
    x |> 
    colnames() |> 
    stringr::str_subset(col_pattern) |>
    stringr::str_remove(col_pattern)  
  
  other_col_names <-
    x |> 
    colnames() |> 
    stringr::str_subset(col_pattern, negate  = TRUE) |>
    stringr::str_subset(symbol_pattern, negate  = TRUE)   
  
  value_symbol_col_name <- 
    suffix_names |>
    purrr::map(\(.suffix){
      c(col_prefix, symbol_prefix) |>
        purrr::map(\(.prefix){
          paste0(.prefix, .suffix)
        }) |> 
        unlist()
    }) |> 
    unlist()  
  
  
  x2 <- 
    x |>
    purrr::set_names(c(other_col_names, value_symbol_col_name)) 
  
  
  x3 <-
    suffix_names |> 
    purrr::map_dfr(\(.suffix){
      #.suffix <- ''
      x2 |> 
        dplyr::select(tidyselect::all_of(other_col_names), tidyselect::matches(.suffix))  |> 
        dplyr::rename_with(~{stringr::str_remove(.x, .suffix)}) |>
        dplyr::mutate(!!sym(paste0(col_prefix, col_type_suffix)) := .suffix)
    }) 
  x3 |>
    janitor::clean_names()
}



