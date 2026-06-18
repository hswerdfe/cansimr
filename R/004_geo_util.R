


#' cansim_decode_geo_name
#'    takes a filename and returns information that tells us what metadata is encoded in the file name
#' @param file_name 
#'
#' @returns A list of information aboutthe filename
#' @export
#'
#' @examples
#'     cansim_decode_geo_name(file_name = 'lfed000b21g_e') 
#'     cansim_decode_geo_name(file_name = 'lfed001b21g_e')
#'     cansim_decode_geo_name(file_name = 'lfed001z21g_f') 
#'     cansim_decode_geo_name(file_name = 'lrmr000b21g_f.gml')
#'     cansim_decode_geo_name(file_name = 'gpr_000a6g_e')                                
#' file_name = 'lcma000a16g_e'
cansim_decode_geo_name <- function(file_name){
  lst <- list()

  year2 <- file_name |> str_sub(9,10)
  year4 <- clean_year4(year2)


  lang1 <- file_name |> str_sub(13,13)
  lang2 <- lang1 |> clean_language(2)


  file_type_code <- file_name |> str_sub(11,11)
  file_type_name <- file_type_lookup_func(language = lang1) |> filter(lvl == file_type_code) |> pull(name)
  
  projection_code <- file_name |> str_sub(1,1)
  projection_name <- projection_lookup_func(language = lang1)|> filter(lvl == projection_code) |> pull(name)
  
  bound_choices <- cansim_boundry_choices(ref_year = year4, language = lang1)
  boundry_lvl_name <- 
    bound_choices |> filter(lvl == str_sub(file_name, 2,4))



  dc_choices <- digital_or_cartographic_lookup_func(language = lang1)
  dc_lvl_name <- dc_choices |> filter(lvl == str_sub(file_name, 8,8))
  lst(
    file_name = file_name,
    projection = list(
      code = projection_code,
      name = projection_name
    ),
    boundry = list(
      code = boundry_lvl_name$lvl,
      name = boundry_lvl_name$name
    ),
    digital_or_cartographic = list(
      code = dc_lvl_name$lvl,
      name = dc_lvl_name$name
    ),
    file_type = list(
      code = file_type_code,
      name = file_type_name
    ),
    year = year4,
    lang = lang2
  )
}
 

