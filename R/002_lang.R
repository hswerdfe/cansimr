
#' Language Check Functions
#'
#' These functions is_english() and is_french() are used to determine if a given string represents English or French.
#'
#' @param x A string
#' @returns boolean
#' @examples
#'
#' # Example usage
#' is_english("english")  # TRUE
#' is_english("EN")  # TRUE
#' is_french("french")  # TRUE
#' is_french("FR")  # TRUE
#' is_same_language('french', 'FR')
#' is_same_language('en', 'English')
#' is_same_language('french', 'English')
#' @name language_checks
#' @rdname language_checks


#' @name is_english
#' @rdname language_checks
is_english <- function(x){
  stringr::str_remove_all(stringr::str_to_lower(stringr::str_squish(x)), '(^_|_$)') %in% c('e','en', 'eng', 'english')
}


#' @name is_french
#' @rdname language_checks
is_french <- function(x){
  stringr::str_remove_all(stringr::str_to_lower(stringr::str_squish(x)), '(^_|_$)') %in% c('f', 'fr', 'fra', 'fre', 'french')
}


#' @name is_same_language
#' @rdname language_checks
is_same_language <- function(a, b){
  ( is_french(a) & is_french(b) ) | ( is_english(a) & is_english(b) )
}






#' Clean Language Functions
#'
#' These functions are used to determine if a given string represents English or French.
#'
#' @param x A string
#' @param num a number either 2 or 3
#' @returns string
#' @examples
#'
#' # Example usage
#' clean_language3("english")  # TRUE
#' clean_language3("EN")  # TRUE
#' clean_language2("french")  # TRUE
#' clean_language3("FR")  # TRUE
#' clean_language1('FRENCH')
#' @name language_clean
#' @rdname language_clean
clean_language <- function(x, n){
  if (is_english(x)){
    return( stringr::str_sub('english', 1, n) )
  }
  
  if (is_french(x)){
    if (n == 3){
      return( 'fra' )
    }

    return( stringr::str_sub('french', 1, n) )
  }  
}
#' @rdname language_clean
clean_language3 <- function(x, n = 3){clean_language(x,n)}
clean_language2 <- function(x, n = 2){clean_language(x,n)}
clean_language1 <- function(x, n = 1){clean_language(x,n)}


# clean_year4(75)
# clean_year4(26)
# clean_year4(2026)
# clean_year4(1926)
clean_year4 <- function(x){
  x_str <- as.character(x) |> stringr::str_pad(width = 2, side = "left", pad = "0")
  x_int <- as.integer(x)
  dplyr::case_when(
    nchar(x_str) == 4 ~ x_int,
    nchar(x_str) == 2 ~ {
      cntry <- if_else(x_int < 50, '20', '19')
      as.integer(paste0(cntry, x_str))
    },
    .default = NA
  )
}
# clean_year2(2019)
# clean_year2(1975)
clean_year2 <- function(x, year2_int_or_char = 'int'){
  x_str <- as.character(x) |> stringr::str_pad(width = 2, side = "left", pad = "0")
  x_int <- as.integer(x)
  ret_val <- 
    dplyr::case_when(
      nchar(x_str) == 2 ~ x_int,
      nchar(x_str) == 4 ~ {
        as.integer(
          stringr::str_sub(x_str, 3,4)
        )
      },
      .default = NA
    )  
  if (year2_int_or_char == 'int'){
    return(ret_val)
  } else if  (year2_int_or_char == 'char'){
    return(formatC(ret_val, width = 2, flag = "0"))
  }
}
