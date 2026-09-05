


require(stringr)
require(dplyr)
require(tools)
require(janitor)
require(fs)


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



cansim_default_closure_maker_lang <- function(en_X, fr_X, ...){
  closure_var_en <- en_X
  closure_var_fr <- fr_X
  
  # Add lang = NULL as an optional argument
  function(language = cansim_default_language(), lang = NULL){
    
    # If lang is explicitly provided, override language with its value
    if (!is.null(lang)) {
      language <- lang
    }
    
    if (is_english(language)) {
      closure_var_en
    } else if ( is_french(language) ){
      closure_var_fr
    } else{
      glueDo::glue_stop('the language passed in is `{language}`, which is not supported. make sure it is either englsh or french')
    }
  }
}
  
  



cansim_default_dir <- cansim_default_closure_maker(tools::R_user_dir("cansimr", which = "data"))
cansim_default_download_dir <- cansim_default_closure_maker(X = fs::path(cansim_default_dir(), 'download'))


cansim_default_data_table_dir <- cansim_default_closure_maker(X = fs::path(cansim_default_dir(), 'data', 'table'))
cansim_default_data_geo_dir <- cansim_default_closure_maker(X = fs::path(cansim_default_dir(), 'data', 'geo'))
cansim_default_data_dir <- function(geo_or_table){
  case_match(
    geo_or_table,
    'geo' ~ cansim_default_data_geo_dir(), 
    'table' ~ cansim_default_data_table_dir(), 
    .default = NA
  )
}

cansim_default_language <- cansim_default_closure_maker(X = 'english')
cansim_default_geo_year <- cansim_default_closure_maker(X = '2021')
#cansim_default_projection <- cansim_default_closure_maker(X = 'lambert')
#cansim_default_coverage <- cansim_default_closure_maker(X = '000')

cansim_default_target_crs <- cansim_default_closure_maker(X = 3347)
cansim_default_boundry_level <- cansim_default_closure_maker(X = 'Provinces/territories')
cansim_default_geo_tolerance_meters <- cansim_default_closure_maker(X = 25)

cansim_default_geo_max_vertices <- cansim_default_closure_maker(5000000)





cansim_default_end_reference_period_col <-  cansim_default_closure_maker_lang('end_reference_period', 'fin_de_la_periode_de_reference')

cansim_default_coord_id_col <-  cansim_default_closure_maker_lang('coordinate', 'coordonnees')
cansim_default_member_name_col <-  cansim_default_closure_maker_lang('member_name', 'nom_du_membre')
cansim_default_dimension_name_col <-  cansim_default_closure_maker_lang('dimension_name', 'nom_de_la_dimension')
cansim_default_dimension_id_col <-  cansim_default_closure_maker_lang('dimension_id', 'numero_didentification_de_la_dimension')
cansim_default_mem_id_col <-  cansim_default_closure_maker_lang('member_id', 'numero_didentification_du_membre')
cansim_default_parent_id_col <-  cansim_default_closure_maker_lang('parent_member_id', 'numero_didentification_du_membre_parent')
cansim_default_geo_dim_name <-  cansim_default_closure_maker_lang('Geography', 'Géographie')
cansim_default_dim_name_col <-  cansim_default_closure_maker_lang('dimension_name', janitor::make_clean_names('Nom de la dimension'))
cansim_default_dim_id_col <-  cansim_default_closure_maker_lang('dimension_id', janitor::make_clean_names("Numéro d'identification de la dimension"))
cansim_default_product_id_nm <-  cansim_default_closure_maker_lang('product_id', 'numero_didentification_du_produit')
cansim_default_title_nm <-  cansim_default_closure_maker_lang('cube_title', janitor::make_clean_names('Titre du cube'))

cansim_default_frequency <-  cansim_default_closure_maker_lang('frequency', 'frequence')

cansim_default_ref_date <-  cansim_default_closure_maker_lang('ref_date', 'periode_de_reference')

cansim_default_value <-  cansim_default_closure_maker_lang('value', 'valeur')
cansim_default_scale_factor_nm <-  cansim_default_closure_maker_lang('scalar_factor', 'facteur_scalaire')
cansim_default_scale_factor_id_nm <-  cansim_default_closure_maker_lang('scalar_fscalar_idactor', 'identificateur_scalaire')
cansim_default_uom_nm <-  cansim_default_closure_maker_lang('uom', 'unite_de_mesure')
cansim_default_uom_id_nm <-  cansim_default_closure_maker_lang('uom_id', 'identificateur_dunite_de_mesure')
cansim_default_file_type <-  cansim_default_closure_maker_lang("Geography Markup Language (.gml)", "Langage de balisage géographique (.gml)")
cansim_default_digital_or_cartographic <-  cansim_default_closure_maker_lang('digital', 'numérique')


cansim_default_timeout_full <- cansim_default_closure_maker(900)
cansim_default_timeout_connect <- cansim_default_closure_maker(5)




cansim_default_min_lookup_string_sim <- cansim_default_closure_maker(0.5)