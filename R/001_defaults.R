


require(stringr)
require(dplyr)
require(tools)


#' cansim_default_closure_maker
#'
#' 
#' 
#' @param x A varaibe
#' @returns a function that is for getting this value back.
#' @examples
#'   aaa_val <- cansim_default_closure_maker(X = 'aaa')
#'   aaa_val()
cansim_default_closure_maker <- function(X, ...){
  closure_var_x <- X
  function(x = closure_var_x){
    closure_var_x <<- x
    closure_var_x
  }  
}

cansim_default_dir <- cansim_default_closure_maker(tools::R_user_dir("cansimr", which = "data"))
cansim_default_download_dir <- cansim_default_closure_maker(X = fs::path(cansim_default_dir(), 'download'))
cansim_default_data_dir <- cansim_default_closure_maker(X = fs::path(cansim_default_dir(), 'data'))
cansim_default_data_table_dir <- cansim_default_closure_maker(X = fs::path(cansim_default_data_dir(), 'table'))
cansim_default_data_geo_dir <- cansim_default_closure_maker(X = fs::path(cansim_default_data_dir(), 'geo'))


cansim_default_language <- cansim_default_closure_maker(X = 'english')
cansim_default_geo_year <- cansim_default_closure_maker(X = '2021')
#cansim_default_projection <- cansim_default_closure_maker(X = 'lambert')
#cansim_default_coverage <- cansim_default_closure_maker(X = '000')

cansim_default_target_crs <- cansim_default_closure_maker(X = 3347)
cansim_default_boundry_level <- cansim_default_closure_maker(X = 'Provinces/territories')
cansim_default_geo_tolerance_meters <- cansim_default_closure_maker(X = 25)

#cansim_default_file_type <- cansim_default_closure_maker(X = 'Geography Markup Language')
cansim_default_file_type <- function(lang){
       if (is_english(lang)) {
        "Geography Markup Language (.gml)"
      } else {
        "Langage de balisage géographique (.gml)"
      } 
}
#cansim_default_digital_or_cartographic <- cansim_default_closure_maker(X = 'digital')
cansim_default_digital_or_cartographic <- function(lang){
        if (is_english(lang)) {
        "digital"
      } else {
        "numérique"
      }
}


cansim_default_data_dir <- function(geo_or_table){
  case_match(
    geo_or_table,
    'geo' ~ cansim_default_data_geo_dir(), 
    'table' ~ cansim_default_data_table_dir(), 
    .default = NA
  )
}

cansim_default_geo_max_vertices <- cansim_default_closure_maker(5000000)






cansim_default_coord_id_col <- function(language = cansim_default_language()){
  if (is_english(language)) {
    'coordinate'
  } else if ( is_french(language) ){
    'coordonnees'
  } else{
    glue_stop('the language passed into cansim_default_coord_id_col is `{language}`, which is not supported')
  }

}
cansim_default_member_name_col <- function(language = cansim_default_language()){
  if (is_english(language)) {
    'member_name'
  } else if ( is_french(language) ){
    'nom_du_membre'
  } else{
    glue_stop('the language passed into cansim_default_member_name_col is `{language}`, which is not supported')
  }

}

cansim_default_dimension_name_col <- function(language = cansim_default_language()){
  if (is_english(language)) {
    'dimension_name'
  } else if ( is_french(language) ){
    'nom_de_la_dimension'
  } else{
    glue_stop('the language passed into cansim_default_member_name_col is `{language}`, which is not supported')
  }

}








cansim_default_mem_id_col <- function(language = cansim_default_language()){
  if (is_english(language)) {
    'member_id'
  } else if ( is_french(language) ){
    'numero_didentification_du_membre'
  } else{
    glue_stop('the language passed into cansim_default_mem_id_col is `{language}`, which is not supported')
  }

}
cansim_default_parent_id_col <- function(language = cansim_default_language()){
  if (is_english(language)) {
    'parent_member_id'
  } else if ( is_french(language) ){
    'numero_didentification_du_membre_parent'
  } else{
    glue_stop('the language passed into cansim_defacansim_default_parent_id_colult_mem_id_col is `{language}`, which is not supported')
  }
}





cansim_default_geo_dim_name <- function(language = cansim_default_language()){
  if (is_english(language)){
      'Geography'
  }else if (is_french(language)){
      'Géographie'
  }else{
      glue_stop('language passed into `cansim_default_geo_dim_name`, must be either english or french. it was `{language}`.')
  }
}



cansim_default_dim_name_col <- function(language = cansim_default_language()){
  if (is_english(language)){
      'dimension_name'
  }else if (is_french(language)){
      make_clean_names('Nom de la dimension')
  }else{
      glue_stop('language passed into `cansim_default_geo_dim_name`, must be either english or french. it was `{language}`.')
  }
}



cansim_default_dim_id_col <- function(language = cansim_default_language()){
  if (is_english(language)){
      'dimension_id'
  }else if (is_french(language)){
      make_clean_names("Numéro d'identification de la dimension")
  }else{
      glue_stop('language passed into `cansim_default_dim_id_col`, must be either english or french. it was `{language}`.')
  }
}

cansim_default_product_id_nm <- function(language = cansim_default_language()){
  if (is_english(language)){
      'product_id'
  }else if (is_french(language)){
      'numero_didentification_du_produit'
  }else{
      glue_stop('language passed into `cansim_default_dim_id_col`, must be either english or french. it was `{language}`.')
  }
}


cansim_default_title_nm <- function(language = cansim_default_language()){
  if (is_english(language)){
      'cube_title'
  }else if (is_french(language)){
      make_clean_names('Titre du cube')
  }else{
      glue_stop('language passed into `cansim_default_title_nm`, must be either english or french. it was `{language}`.')
  }
}




cansim_default_ref_date <- function(language = cansim_default_language()){
  if (is_english(language)){
      'ref_date'
  }else if (is_french(language)){
      'periode_de_reference'
  }else{
      glue_stop('language passed into `cansim_default_ref_date`, must be either english or french. it was `{language}`.')
  }
}




cansim_default_value <- function(language = cansim_default_language()){
  if (is_english(language)){
      'value'
  }else if (is_french(language)){
      'valeur'
  }else{
      glue_stop('language passed into `cansim_default_value`, must be either english or french. it was `{language}`.')
  }
}







cansim_default_scale_factor_nm <- function(language = cansim_default_language()){
  if (is_english(language)){
      'scalar_factor'
  }else if (is_french(language)){
      'facteur_scalaire'
  }else{
      glue_stop('language passed into `cansim_default_scale_factor_nm`, must be either english or french. it was `{language}`.')
  }
}



cansim_default_scale_factor_id_nm <- function(language = cansim_default_language()){
  if (is_english(language)){
      'scalar_fscalar_idactor'
  }else if (is_french(language)){
      'identificateur_scalaire'
  }else{
      glue_stop('language passed into `cansim_default_scale_factor_id_nm`, must be either english or french. it was `{language}`.')
  }
}



cansim_default_uom_nm <- function(language = cansim_default_language()){
  if (is_english(language)){
      'uom'
  }else if (is_french(language)){
      'unite_de_mesure'
  }else{
      glue_stop('language passed into `cansim_default_uom_nm`, must be either english or french. it was `{language}`.')
  }
}



cansim_default_uom_id_nm <- function(language = cansim_default_language()){
  if (is_english(language)){
      'uom_id'
  }else if (is_french(language)){
      'identificateur_dunite_de_mesure'
  }else{
      glue_stop('language passed into `cansim_default_uom_id_nm`, must be either english or french. it was `{language}`.')
  }
}

