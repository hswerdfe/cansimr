

require(dplyr)
require(stringr)
require(glueDo)
require(stringdist)
require(fs)
require(janitor)
require(glue)

#' cansim_bcansim_geo_valid_fiscal_yearsoundry_choices
#' @returns
#'     a vector of integers
#' @examples
#'   cansim_geo_valid_fiscal_years()
cansim_geo_valid_fiscal_years <- function(){
  return(c(2011, 2016, 2021))
}

#      2021     -     eco     -     Écoumène de population     -     fr
#      2016     -     eco     -     Écoumène de population     -     fr
#      2021     -     eca     -     Écoumène agricole     -     fr
#      2016     -     eca     -     Écoumène agricole     -     fr
#      2011     -     eca     -     Écoumène agricole     -     fr
#' cansim_boundry_choices
#'
#' @param ... ignored
#' @param ref_year a year, should be census year and should be 4 digit
#' @param language a language
#' @returns
#'     a string that is the base url for the place to download geo boundry files for the specified year
#' @examples
#'   cansim_boundry_choices()
#'   cansim_boundry_choices(language = 'fr')
#'   cansim_boundry_choices(ref_year = 2011)
cansim_boundry_choices_maker <- function(){
  choices <- 
      "yr     -     code     -     name     -     lang
      2021     -     can     -     Canada     -     en
      2021     -     can     -     Canada     -     fr
      2021     -     reg     -     Geographical regions of Canada     -     en
      2021     -     reg     -     Régions géographiques du Canada    -     fr      
      2021     -     pr_     -     Provinces/territories     -     en
      2021     -     cd_     -     Census divisions     -     en
      2021     -     fed     -     Federal electoral districts     -     en
      2021     -     csd     -     Census subdivisions     -     en
      2021     -     dpl     -     Designated places     -     en
      2021     -     fsa     -     Census forward sortation areas     -     en
      2021     -     er_     -     Economic regions     -     en
      2021     -     car     -     Census agricultural regions     -     en
      2021     -     ccs     -     Census consolidated subdivisions     -     en
      2021     -     cma     -     Census metropolitan areas and census agglomerations     -     en
      2021     -     ct_     -     Census tracts     -     en
      2021     -     pc_     -     Population centres     -     en
      2021     -     da_     -     Dissemination areas     -     en
      2021     -     db_     -     Dissemination blocks     -     en
      2021     -     ada     -     Aggregate dissemination areas     -     en
      2016     -     can     -     Canada     -     en
      2016     -     can     -     Canada     -     fr
      2016     -     reg     -     Geographical regions of Canada     -     en
      2016     -     reg     -     Régions géographiques du Canada    -     fr       
      2016     -     pr_     -     Provinces/territories     -     en
      2016     -     fed     -     Federal electoral districts     -     en
      2016     -     er_     -     Economic regions     -     en
      2016     -     cd_     -     Census divisions     -     en
      2016     -     ada     -     Aggregate dissemination areas     -     en
      2016     -     car     -     Census agricultural regions     -     en
      2016     -     ccs     -     Census consolidated subdivisions     -     en
      2016     -     csd     -     Census subdivisions     -     en
      2016     -     cma     -     Census metropolitan areas and census agglomerations     -     en
      2016     -     ct_     -     Census tracts     -     en
      2016     -     da_     -     Dissemination areas     -     en
      2016     -     db_     -     Dissemination blocks     -     en
      2016     -     dpl     -     Designated places     -     en
      2016     -     pc_     -     Population centres     -     en
      2016     -     fsa     -     Forward Sortation Areas     -     en
      2011     -     can     -     Canada     -     en
      2011     -     can     -     Canada     -     fr     
      2011     -     reg     -     Geographical regions of Canada     -     en
      2011     -     reg     -     Régions géographiques du Canada    -     fr        
      2011     -     pr_     -     Provinces/territories     -     en
      2011     -     fed     -     Federal electoral districts     -     en
      2011     -     er_     -     Economic regions     -     en
      2011     -     cd_     -     Census divisions     -     en
      2011     -     car     -     Census agricultural regions     -     en
      2011     -     ccs     -     Census consolidated subdivisions     -     en
      2011     -     csd     -     Census subdivisions     -     en
      2011     -     cma     -     Census metropolitan areas and Census agglomerations     -     en
      2011     -     ct_     -     Census tracts     -     en
      2011     -     da_     -     Dissemination areas     -     en
      2011     -     db_     -     Dissemination blocks     -     en
      2011     -     dpl     -     Designated places     -     en
      2011     -     pc_     -     Population centres     -     en
      2011     -     fsa     -     Forward sortation areas     -     en
      2021     -     pr_     -     Provinces / territoires     -     fr
      2021     -     dr_     -     Divisions de recensement     -     fr
      2021     -     cef     -     Circonscriptions électorales fédérales     -     fr
      2021     -     sdr     -     Subdivisions de recensement     -     fr
      2021     -     ld_     -     Localités désignées     -     fr
      2021     -     rta     -     Régions de tri d'acheminement     -     fr
      2021     -     re_     -     Régions économiques     -     fr
      2021     -     rar     -     Régions agricoles de recensement     -     fr
      2021     -     sru     -     Subdivisions de recensement unifiées     -     fr
      2021     -     rmr     -     Régions métropolitaines de recensement et agglomérations de recensement     -     fr
      2021     -     sr_     -     Secteurs de recensement     -     fr
      2021     -     cp_     -     Centres de population     -     fr
      2021     -     ad_     -     Aires de diffusion     -     fr
      2021     -     id_     -     Îlots de diffusion     -     fr
      2021     -     ada     -     Aires de diffusion agrégées     -     fr
      2016     -     pr_     -     Provinces / territoires     -     fr
      2016     -     cef     -     Circonscriptions électorales fédérales     -     fr
      2016     -     re_     -     Régions économiques     -     fr
      2016     -     dr_     -     Divisions de recensement     -     fr
      2016     -     rar     -     Régions agricoles de recensement     -     fr
      2016     -     sru     -     Subdivisions de recensement unifiées     -     fr
      2016     -     sdr     -     Subdivisions de recensement     -     fr
      2016     -     ada     -     Aires de diffusion agrégées     -     fr
      2016     -     rmr     -     Régions métropolitaines de recensement et agglomérations de recensement     -     fr
      2016     -     sr_     -     Secteurs de recensement     -     fr
      2016     -     ad_     -     Aires de diffusion     -     fr
      2016     -     id_     -     Îlots de diffusion     -     fr
      2016     -     ld_     -     Localités désignées     -     fr
      2016     -     cp_     -     Centres de population     -     fr
      2016     -     rta     -     Régions de tri d'acheminement     -     fr
      2011     -     pr_     -     Provinces / territoires     -     fr
      2011     -     cef     -     Circonscriptions électorales fédérales     -     fr
      2011     -     re_     -     Régions économiques     -     fr
      2011     -     dr_     -     Divisions de recensement     -     fr
      2011     -     rar     -     Régions agricoles de recensement     -     fr
      2011     -     sru     -     Subdivisions de recensement unifiées     -     fr
      2011     -     sdr     -     Subdivisions de recensement     -     fr
      2011     -     rmr     -     Régions métropolitaines de recensement et agglomérations de recensement     -     fr
      2011     -     sr_     -     Secteurs de recensement     -     fr
      2011     -     ad_     -     Aires de diffusion     -     fr
      2011     -     id_     -     Îlots de diffusion     -     fr
      2011     -     ld_     -     Localités désignées     -     fr
      2011     -     cp_     -     Centres de population     -     fr
      2011     -     eco     -     Écoumènes de population     -     fr
      2011     -     égi     -     Régions de tri d'acheminement     -     fr
      2006     -     can     -     Canada     -     en
      2006     -     can     -     Canada     -     fr  
      2006     -     reg     -     Geographical regions of Canada     -     en
      2006     -     reg     -     Régions géographiques du Canada    -     fr              
      2006     -     pr_     -     Provinces/territories     -     en
      2006     -     fed     -     Federal electoral districts     -     en
      2006     -     er_     -     Economic regions     -     en
      2006     -     cd_     -     Census divisions     -     en
      2006     -     car     -     Census agricultural regions     -     en
      2006     -     ccs     -     Census consolidated subdivisions     -     en
      2006     -     csd     -     Census subdivisions     -     en
      2006     -     cma     -     Census metropolitan areas and census agglomerations     -     en
      2006     -     ct_     -     Census tracts     -     en
      2006     -     da_     -     Dissemination areas     -     en
      2006     -     db_     -     Dissemination blocks     -     en
      2006     -     dpl     -     Designated places     -     en
      2006     -     ua_     -     Urban areas     -     en
      2006     -     ecu     -     Population ecumenes     -     en
      2006     -     pr_     -     Provinces / territoires     -     fr
      2006     -     cef     -     Circonscriptions électorales fédérales (Ordonnance de représentation de 2003)     -     fr
      2006     -     re_     -     Régions économiques     -     fr
      2006     -     dr_     -     Divisions de recensement     -     fr
      2006     -     rar     -     Régions agricoles de recensement     -     fr
      2006     -     sru     -     Subdivisions de recensement unifiées     -     fr
      2006     -     sdr     -     Subdivisions de recensement     -     fr
      2006     -     rmr     -     Régions métropolitaines de recensement et agglomérations de recensement     -     fr
      2006     -     sr_     -     Secteurs de recensement     -     fr
      2006     -     ad_     -     Aires de diffusion     -     fr
      2006     -     id_     -     Îlots de diffusion     -     fr
      2006     -     ld_     -     Localités désignées     -     fr
      2006     -     ru_     -     Régions urbaines     -     fr
      2006     -     eco     -     Écoumènes de population     -     fr" |>     
       I() |> 
      readr::read_delim(delim = ' - ') |> 
      dplyr::mutate_all(stringr::str_squish) |>
      clean_names()  |>
      dplyr::mutate(across(matches('^name_'), stringr::str_to_title)) |>
      mutate(yr = clean_year4(yr))
    function(..., ref_year = cansim_default_geo_year() , language = cansim_default_language()){
      year4 <- clean_year4(ref_year)
      lang2 <- clean_language2(language)
      ret_val <- 
        choices |>
        filter(yr == year4) |>
        filter(lang == lang2) |>
        select(lvl = code, name = name)
      
      if (nrow(ret_val) == 0){
        choices_string <- paste(capture.output(print(choices, n = Inf)), collapse = "\n")
        glue_stop('Tried to lookup a boundry choice ref_year = `{ref_year}`, language = `{language}`. But found no matching boundries.\n Choices are \n {choices_string}')  
      }
      ret_val
    }
}

cansim_boundry_choices <- cansim_boundry_choices_maker()
#cansim_boundry_choices()


  
cansim_boundry_from_schema_maker <- function(){
    choices <- 
"schema_x	boundry_x	lang_x
0516	ada	en
0516	ada	fr
0513	db_	en
0513	id_	fr
0512	ad_	fr
0512	da_	en
0510	cp_	fr
0510	pc_	en
0507	ct_	en
0507	sr_	fr
0504	cma	en
0504	rmr	fr
0503	cma	en
0503	rmr	fr
0502	ccs	en
0502	sru	fr
0501	car	en
0501	rar	fr
0500	er_	en
0500	re_	fr
0011	fsa	en
0011	rta	fr
0006	dpl	en
0006	ld_	fr
0005	csd	en
0005	sdr	fr
0004	cef	fr
0004	fed	en
0003	cd_	en
0003	dr_	fr
0002	pr_	en
0002	pr_	fr
0001	reg	en
0001	reg	fr
0000	can	en
0000	can	fr" |>
  I() |>
  read_delim(delim = '\t')

# The returned inner function
  function(schema, lang = cansim_default_language(), ...) {
    
    # Clean the language vector first
    clean_langs <- clean_language2(lang)
    
    # map2_chr automatically recycles a single length vector (like lang = "en") 
    # to match the length of the schema vector.
    map2_chr(schema, clean_langs, function(s, l) {
      res <- choices |>
        filter(schema_x == s & lang_x == l) |>
        pull(boundry_x)
      
      # Handle cases where no match or multiple matches are found to prevent map2 from crashing
      if (length(res) == 0) return(NA_character_)
      return(res[1]) 
    })
  }
}
cansim_boundry_from_schema <- cansim_boundry_from_schema_maker()



file_finder = function(dat, lang = cansim_default_language()){
      lang2 <- clean_language2(lang)

cansim_boundry_choices()
extract_dguid_boundary_file
      file_info_from_dguid <- 
      dat |> 
        cansim_decode_dguid_attach() |> 
        distinct(dguid_year, dguid_type, dguid_schema) |>
        filter( ! is.na(dguid_year)) |> 
        filter( ! is.na(dguid_type ))  |> 
        filter( ! is.na(dguid_schema ))  |>
        rename_all(~{str_remove(.x, '^dguid_')}) |> 
        left_join(
            dgid_maker_lookup ,
            by = join_by(year, schema)   
        )
      needed <- file_info_from_dguid[c('year' , 'type.x', 'type.y', 'schema', glue('name_type_{lang2}'))] |>
        rename_all(~{stringr::str_remove(.x, glue('_{lang2}$'))})
      
        
      needed |> 
        purrr::pmap(\(year, name_type, ...){
          ref_year = year
          geo_boundry_file_name(ref_year = ref_year, boundry = name_type)
        }) |>
        unlist()
      geo_boundry_file_name()
      dgid_maker_lookup |> filter(schema == '0002') |> select(year, schema, type)
    }
  



#' cansim_data_url_geo_base
#'
#' @param ... ignored
#' @param ref_year a year, should be census year and should be 4 digit
#' @returns
#'     a string that is the base url for the place to download geo boundry files for the specified year
#' @examples
#'   cansim_data_url_geo_base()
#'   cansim_data_url_geo_base(ref_year = 2011)
cansim_data_url_geo_base_maker <- function(){
  choices <- 
    cansim_read_name_value(
      '2021 , https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/boundary-limites/files-fichiers
      2016 ,  https://www12.statcan.gc.ca/census-recensement/2011/geo/bound-limit/files-fichiers/2016
      2011 , https://www12.statcan.gc.ca/census-recensement/2011/geo/bound-limit/files-fichiers
      2006 , https://www12.statcan.gc.ca/census-recensement/2011/geo/bound-limit/files-fichiers'
      , delim = ','
    ) |>
      mutate(lvl = clean_year4(lvl))
    function(..., ref_year = cansim_default_geo_year()){
       year4 <- clean_year4(ref_year)
       choices |>
         filter(lvl == year4) |>
         pull(name)
    }
}
cansim_data_url_geo_base <- cansim_data_url_geo_base_maker()
#cansim_data_url_geo_base()




#' geo_file_pattern
#'  used in geo_boundry_file_name
#' 
#' @param ref_year a year, should be census year and should be 4 digit
#' @returns
#'     A string that is a pattern to use in a glue::glue type function, based on the year
#' @examples
#'   geo_file_pattern()
#'   geo_file_pattern(ref_year = 2011)
geo_file_pattern_maker <- function(){
  choices <- 
   cansim_read_name_value( 
          '2021 , l{boundry_cd}000{cart_dig}{year2}{file_type}_{lang1}
        2016 , l{boundry_cd}000{cart_dig}{year2}{file_type}_{lang1}
        2011 , g{boundry_cd}000{cart_dig}{year2}{file_type}_{lang1}
        2006 , g{boundry_cd}000{cart_dig}{year2}{file_type}_{lang1}',
        delim = ','
   )  |>
      mutate(lvl = clean_year4(lvl))
  
  
  function(..., ref_year = cansim_default_geo_year()){
    year4 <- clean_year4(ref_year)
    selected_choice <- 
        choices |>
        filter(lvl == year4) |>
        pull(name)
    
    if (length(selected_choice) != 1){
      glue_stop('Failed to find a unique geo_file_pattern, ref_year = {ref_year}. years avaliable are choices = ({paste0(choices$lvl, collapse = " , ")}). ')
    }
    selected_choice
  }
}
geo_file_pattern <- geo_file_pattern_maker()



#' digital_or_cartographic_lookup_func
#'
#' @param ... Ignored
#' @param language defaults to cansim_default_language()
#'
#' @returns a dataframe with lvl and name columns#'
#' @examples
#'   digital_or_cartographic_lookup_func(ref_date = 'en')
#'   digital_or_cartographic_lookup_func() 
digital_or_cartographic_lookup_func <- function(
    ..., 
    language = cansim_default_language()
) {

  txt <-
      if (is_english(language)) {
        "a - digital
         b - cartographic"
      } else {
        "a - numérique
         b - cartographique"
      }
  cansim_read_name_value(txt)
}






#' file_type_lookup_func
#'
#' 
#'    used in geo_boundry_file_name
#'  Copy and paste from https://www150.statcan.gc.ca/n1/pub/92-160-g/92-160-g2021002-eng.htm
#'                      https://www150.statcan.gc.ca/n1/pub/92-160-g/92-160-g2021002-fra.htm
#'
#' @param ... Ignored
#' @param language language
#'
#' @returns
#'
#' @examples
#'     file_type_lookup_func(language = 'en')
#'     file_type_lookup_func(language= 'fr') 
file_type_lookup_func <- function(
    ...,
    language = cansim_default_language()
){
  
  txt <-
      if (is_english(language)) {
        "a - Shapefile (.shp)
         f - File Geodatabase (.gdb)
         g - Geography Markup Language (.gml)
         s - Services (Esri® REST and Web Map Service [WMS])"
      } else {
        "a - Shapefile (.shp)
         f - Fichier Geodatabase (.gdb)
         g - Langage de balisage géographique (.gml)
         s - Services (Esri® REST et Service de cartographie Web [WMS])"
      }
  cansim_read_name_value(txt)
}




#' projection_lookup_func
#'
#' @param language default cansim_default_language()
#'
#' @returns
#'    A tibble of lvl and name that are valid for the language given
#' @examples
#'     projection_lookup_func(language = 'en')
#'     projection_lookup_func(language= 'fr') 
projection_lookup_func <- function(language = cansim_default_language()){
  txt <-
      if (is_english(language)) {
        "l - Lambert conformal conic
         g - Geographic"
      } else {
        "l - Conique conforme de Lambert
         g - Géographique"
      }
  cansim_read_name_value(txt)  
}


#' Generate Statistics Canada Boundary File Names
#'
#' These functions construct the standardized file names used by Statistics Canada for 
#' geographic boundary files. `geo_boundry_file_name` provides the base name without 
#' an extension, while `geo_boundry_file_name_orig` returns the full filename with the 
#' appropriate file extension.
#'
#' @details 
#' Source: \url{https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/boundary-limites/index-eng.cfm}
#'
#' @param ref_year A 4-digit census year. Defaults to `cansim_default_geo_year()`.
#' @param lang Language of the boundary file. Defaults to `cansim_default_language()`.
#' @param boundry A code indicating the geography level (e.g., 'pr_' for 'provinces', 
#'   'cma' for 'census metro area'). Defaults to `cansim_default_boundry_level()`.
#' @param digital_or_cartographic Either 'digital' or 'cartographic'. Digital files are 
#'   typically smaller and do not necessarily hug the coastline. Defaults to 
#'   `cansim_default_digital_or_cartographic(lang)`.
#' @param file_type The file format (e.g., 'GML', 'SHP'). Defaults to `cansim_default_file_type(lang)`.
#' @param ... Passed to internal functions; currently ignored for `geo_boundry_file_name`.
#'
#' @returns 
#' * `geo_boundry_file_name`: A character string representing the base name of the 
#'   geo file (no directory, URL, or extension).
#' * `geo_boundry_file_name_orig`: A character string representing the full filename 
#'   including the appropriate file extension.
#'
#' @export
#' @examples
#' # Get base name
#' geo_boundry_file_name()
#' geo_boundry_file_name(ref_year = 2011)
#'
#' # Get full filename
#' geo_boundry_file_name_orig(ref_year = 2011)
#' geo_boundry_file_name_orig(ref_year = 2011, file_type = 'shp')
geo_boundry_file_name <- function(
  ref_year = cansim_default_geo_year(),
  lang = cansim_default_language(),   
  boundry = cansim_default_boundry_level(),
  digital_or_cartographic = cansim_default_digital_or_cartographic(lang), 
  file_type = cansim_default_file_type(lang),
  ...
){
  year2 <- clean_year2(ref_year, 'char')
  
  boundry_level_lookup <- cansim_boundry_choices(ref_year = ref_year, language = lang)
  boundry_cd <- lvl_from_name(nm = boundry, lookup = boundry_level_lookup)


  doc_lookup <- digital_or_cartographic_lookup_func(language = lang)
  cart_dig <- lvl_from_name(digital_or_cartographic, doc_lookup)

  file_type_lookup <- file_type_lookup_func(language = lang)
  file_type <- lvl_from_name(file_type, file_type_lookup)

  lang1 <- clean_language1(lang)
  
  pattern <- geo_file_pattern(ref_year  = ref_year )
  glue::glue(pattern)
}





#' @rdname geo_boundry_file_name
#' @export
geo_boundry_file_name_orig <-function(...){
  base_file_name <- geo_boundry_file_name(...)
  #base_file_name <- geo_boundry_file_name(ref_year = 2006)

  file_extension <- 
    cansim_decode_geo_name(base_file_name) |> 
    magrittr::extract2('file_type') |> 
    magrittr::extract2('name') |> 
    stringr::str_extract(pattern = '\\(\\..*\\)') |>
    stringr::str_remove_all('^\\(|\\)$')  

  paste0(base_file_name, file_extension)
}


#' geo_boundry_file_name_tolerance
#'
#'   Final File name to read in after conversion and simplification
#' 
#' @param ... passed to geo_boundry_file_name
#' @param base_file_name defaults to geo_boundry_file_name(...)
#' @param tolerance_meters Defaults to  cansim_default_geo_tolerance_meters()
#' @param target_crs Defaults to  cansim_default_target_crs()
#' @param file_extension Defaults to 'rds'
#' @returns
#'     A final name for a geo file, no directory 
#' @examples
#'   geo_boundry_file_name_tolerance()
#'   geo_boundry_file_name_tolerance(ref_year = 2011)
#'   geo_boundry_file_name_tolerance(tolerance_meters = 123)
#'   geo_boundry_file_name_tolerance(tolerance_meters = NA)
#'   geo_boundry_file_name_tolerance(tolerance_meters = NULL)
geo_boundry_file_name_tolerance <- function(
    ..., 
    base_file_name = geo_boundry_file_name(...),
    tolerance_meters = cansim_default_geo_tolerance_meters(),
    target_crs = cansim_default_target_crs(),
    file_extension = 'rds'
  ){
    if ( is.null(tolerance_meters) ){
        return (glue::glue('{base_file_name}_crs_{target_crs}.{file_extension}'))
    }
      if ( is.na(tolerance_meters) ){
        return (glue::glue('{base_file_name}_crs_{target_crs}.{file_extension}'))
    }
    if (! is.numeric(tolerance_meters) ){
      glue_stop('Error tolerance_meters must be a number it was `{tolerance_meters}`')
    }
      if (tolerance_meters <= 0 ){
      glue_stop('Error tolerance_meters must be a positive number. It was `{tolerance_meters}`')
    }
  
    glue::glue('{base_file_name}_crs_{target_crs}_tolerance_{tolerance_meters}m.{file_extension}')
}

#' geo_boundry_file_name_final
#'
#'   Final File name to read in after conversion and simplification
#' 
#' @param ... passed to geo_boundry_file_name
#' @param tolerance_meters Defaults to  cansim_default_geo_tolerance_meters()
#' @param file_extension Defaults to 'rds'
#' @returns
#'     A final name for a geo file, no directory 
#' @examples
#'   geo_boundry_file_name()
#'   geo_boundry_file_name(ref_year = 2011)
#'  geo_boundry_file_name(ref_year = 2012)
geo_boundry_file_name_final <-function(
  ...,
  tolerance_meters = cansim_default_geo_tolerance_meters(),
  file_extension = 'rds'
)
{
  base_file_name <- geo_boundry_file_name(...)
  paste0(base_file_name, '_', tolerance_meters, '.', file_extension)
}




#' cache_dguid, find_dguid_file, cache_dguid_get, cache_all_local_dguid
#' 
#'  These functions work with a cache of dguids and records the file name.
#' 
#' 
#' 
# cache_dguid_maker <- function(){
#   cache <- tibble::tibble(
#     dguid = character(), base_file_name = character() 
#   )
#   list(
#     add_cache = function(new_dguid, new_base_file_name){
#       new_dguid <- as.character(new_dguid)
#       new_base_file_name <- as.character(new_base_file_name)
#       new_cache <- tibble::tibble(dguid = new_dguid, base_file_name = new_base_file_name)
#       cache <<- 
#         cache |>
#         filter(base_file_name != new_base_file_name) |>
#         bind_rows(new_cache)
#       return(cache)
#     },

#     find_dguid_file = function(find_dguid){
#       find_dguid <- as.character(find_dguid)
#       starter <- tibble::tibble(dguid = find_dguid)
#       all_file_matches <- 
#         starter |>
#         left_join(cache,  by  = join_by(dguid), multiple = 'all')

#       best_files <- all_file_matches |>
#         count(base_file_name, sort = TRUE) |>
#         filter(! is.na(base_file_name))

#       single_and_no_file_match <- 
#         all_file_matches |> 
#         mutate(n = n(), .by = dguid) |>
#         filter(n == 1) |>
#         select(-n)

#       no_file_match <- 
#         single_and_no_file_match |>
#         filter(is.na(base_file_name)) |>
#         mutate(uid  = extract_dguid_uid(dguid)) |>
#         select(-base_file_name )

#       cache |>
#         mutate(uid  = extract_dguid_uid(dguid)) |>
#         inner_join(no_file_match, 
#             by = 'uid', suffix = c('.cache','.find')) |>
#         arrange(uid)

#       readRDS(fs::path(cansim_default_data_geo_dir(), 'lcma000a16g_e','lcma000a16g_e.rds')) |>
#         filter(str_detect(cmapuid ,'205'))
      
#       multiple_file_match <- 
#         all_file_matches |> 
#         mutate(n = n(), .by = dguid) |>
#         filter(n > 1)  |>
#         select(-n)   

#       multiple_file_match_best <- 
#       multiple_file_match |>
#         left_join(best_files, by = join_by(base_file_name), multiple = 'all') |>
#         slice_max(n, n =1,with_ties = FALSE, by = dguid) |>
#         select(-n)

#       starter |>
#         left_join(
#           bind_rows(
#             single_and_no_file_match, 
#             multiple_file_match_best, 
#           ), 
#           by  = join_by(dguid),
#           relationship  = 'many-to-one'
#         ) |>
#           pull(base_file_name)
#     },

#     cache_all_local_dguid = function(dir = cansim_default_data_geo_dir()){
      
#       sub_dirs <- 
#         list.dirs(dir, recursive = FALSE, full.names = FALSE) |>
#         str_subset('^[lg][a-z]{2}[[a-z]_]000[ab][0-9]{2}[a-z]_[ef]')

#       files_cached <- 0
#       dguids_cached <- 
#       sub_dirs |> 
#         purrr::map(\(base_file_name){

#           final_file_name <- fs::path(dir, base_file_name , paste0(base_file_name, '.rds'))
#           if (file.exists(final_file_name)){
#             glue_message('reading in and caching already downloaded dguids for {base_file_name}')

#             tmp_geo_df <- readr::read_rds(final_file_name)  

#             if ('dguid' %in% (tmp_geo_df |> colnames())){
#               tmp_geo_df |> distinct(dguid) |> pull() |> 
#                   cache_dguid(new_base_file_name = base_file_name)
#             }else{
#               glue_warning('Looking as `{base_file_name}` but unable to cache dguid because column missing. column names = ({tmp_geo_df |> colnames() |> paste0(collapse = ", ")})')
#             }
#           }
#         })
#     },
#     get_cache = function(){
#       cache
#     }
#   )
# }

# G_CACHE_DGUID <- cache_dguid_maker()
#cache_dguid <- cache_dguid_maker_tmp$add_cache
#find_dguid_file <- cache_dguid_maker_tmp$find_dguid_file
#cache_dguid_get <- cache_dguid_maker_tmp$get_cache
#cache_all_local_dguid <- cache_dguid_maker_tmp$cache_all_local_dguid
#cache_all_local_dguid()
#cache <- cache_dguid_get()
#cache_dguid_get() |>
#  mutate(dguid_yr = extract_dguid_year(dguid)) |> 
#  count(dguid_yr, base_file_name)







# cache_all_geo_dguid <- function(){
#   cansim_geo_valid_fiscal_years() |> 
#     purrr::map(\(.year){
#       #.year = 2016
#       cansim_boundry_choices(ref_year = .year) |> 
#         purrr::pmap(\(...){
#           curr_boundry <- list(...)$lvl
#           curr_boundry_name <- list(...)$name
#           #.year = 2021
#           #curr_boundry = 'fsa'
#           glue_print('{.year}, {curr_boundry}, {curr_boundry_name}')
#           cansim_get_geo(ref_year = .year, boundry = curr_boundry )
#         })
#     })
# }





#' cansim_download_geo
#'
#'   https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/boundary-limites/index-eng.cfm
#' 
#' @param ... Passed to both cansim_data_url_geo_base and geo_boundry_file_name
#' @param ref_year a year, should be census year and should be 4 digit
#' @param boundry a code that indicates what to downloade pr_ = 'provinces', 'cma' = ècensus metro areaè
#' @param digital_or_cartographic either the word 'digital' or 'catographic', digital files are smaller and to not hug the coastline
#' @param file_type
#' @param lang
#' @returns
#'     A base name for a geo file, no directory or url or extension
#' @examples
#'   cansim_download_geo()
#'   cansim_download_geo(ref_year = 2011)
#'   cansim_download_geo(ref_year = 2011, boundry = 'fsa', lang = 'en', digital_or_cartographic = 'a', file_type = 'g')
# cansim_download_geo <- function(
#   ..., 
#   base_download_dir = cansim_default_download_dir(),
#   base_data_dir = cansim_default_data_geo_dir()
# ) {
  
#   #download_dir <- fs::path(base_download_dir, cansimTableNumber)
#   #create_dir_if(download_dir)
#   base_url <- cansim_data_url_geo_base(...)
#   #base_url <- cansim_data_url_geo_base(ref_year = 2021, boundry = 'cma', lang = 'en', digital_or_cartographic = 'a', file_type = 'g')
#   #base_url <- cansim_data_url_geo_base(boundry  = 'cma', ref_year = 2016)
#   #base_url <- cansim_data_url_geo_base(ref_year = 2011, boundry = 'fsa', lang = 'en', digital_or_cartographic = 'a', file_type = 'g')
#   #base_url <- cansim_data_url_geo_base(ref_year = 2021, boundry = 'fsa')
#   base_file_name <- geo_boundry_file_name(...)
#   #base_file_name <- geo_boundry_file_name(boundry  = 'cma', ref_year = 2016)
#   #base_file_name <- geo_boundry_file_name(ref_year = 2021, boundry = 'fsa')
#   #base_file_name <- geo_boundry_file_name(ref_year = 2021, boundry = 'cma', lang = 'en', digital_or_cartographic = 'a', file_type = 'g')
#   #base_file_name <- geo_boundry_file_name(ref_year = 2011, boundry = 'fsa', lang = 'en', digital_or_cartographic = 'a', file_type = 'g')

#   full_download_file <- fs::path(base_url, paste0(base_file_name, '.zip'))
#   files_extracted <- download_extract_zip_geo(url = full_download_file)
                 
#   extract_dir <- dirname(files_extracted) |> unique() 

  
#   file_extension <- 
#     cansim_decode_geo_name(base_file_name) |> 
#     magrittr::extract2('file_type') |> 
#     magrittr::extract2('name') |> 
#     stringr::str_extract(pattern = '\\(\\..*\\)') |>
#     stringr::str_remove_all('^\\(|\\)$')


#   orig_file_name <- geo_boundry_file_name_orig(...)
#   tmp_geo_df <-
#     fs::path(extract_dir,paste0(base_file_name, file_extension)) |> 
#     sf::st_read() |>
#     janitor::clean_names()

#   # normalize geometry column name — older files use 'cartographicBoundary' or other names
#   geom_col <- base::attr(tmp_geo_df, 'sf_column')
#   if (geom_col != 'geometry') {
#     tmp_geo_df <- 
#       tmp_geo_df |> 
#       dplyr::rename(geometry = all_of(geom_col)) |> 
#       sf::st_set_geometry('geometry')
#   }
  
#   if (! 'dguid' %in% (tmp_geo_df |> colnames())){
#     file_info <- cansim_decode_geo_name(base_file_name)
#     if ( 'cmauid' %in% colnames(tmp_geo_df)){
#       tmp_geo_df <- 
#         tmp_geo_df |>
#           mutate(
#             dguid = paste0(file_info$year, 'S', '0503', cmauid)
#           )
#     }

#   }
  
#   list.files(extract_dir, full.names = TRUE) |>
#     file.remove()
  

  
  
#   final_file_dir <- fs::path(  base_data_dir, base_file_name)

#   tmp_geo_df |> 
#     readr::write_rds(fs::path(final_file_dir ,paste0(base_file_name, '.rds')))

#   if ('dguid' %in% (tmp_geo_df |> colnames())){
#     tmp_geo_df |> distinct(dguid) |> pull() |> 
#       G_CACHE_DGUID$add_cache(new_base_file_name = base_file_name)
#   }else{
#     glue_warning('Downloaded `{base_file_name}` but unable to cache dguid because column missing. column names = ({tmp_geo_df |> colnames() |> paste0(collapse = ", ")})')
#   }
#   list.files(final_file_dir, full.names = TRUE)
# }


#' cansim_drop_geo_hard_cache
#'
#' 
#'  Removes the harddrive cache of a geofile
#' 
#' @param ... Passed to geo_boundry_file_name(...)
#' @param base_download_dir defaults to cansim_default_download_dir()
#' @param base_data_dir defaults to cansim_default_data_geo_dir()
#' @returns
#'     True
#' @export
#' @examples
#'   cansim_drop_geo_hard_cache()
#'   cansim_drop_geo_hard_cache(ref_year = 2011)
#'   cansim_drop_geo_hard_cache(ref_year = 2011, boundry = 'fsa', lang = 'en', digital_or_cartographic = 'a', file_type = 'g')
cansim_drop_geo_hard_cache <- function(
    ..., 
  base_download_dir = cansim_default_download_dir(),
  base_data_dir = cansim_default_data_geo_dir()
){
  base_file_name <- geo_boundry_file_name(...)
  full_download_file <- fs::path(base_download_dir, paste0(base_file_name, '.zip'))
  cache_dir <- fs::path(base_data_dir, base_file_name)


  if (fs::file_exists(full_download_file)) {
    fs::file_delete(full_download_file)
  }
  if (fs::dir_exists(cache_dir)) {
    fs::dir_delete(cache_dir)
  }
  TRUE
}
#' cansim_drop_geo_hard_cache_all
#'
#' 
#'  Removes the harddrive cache of all .rds geofiles
#' 
#' @param hard_cache_pattern a pattern to look for in files to remove '\\.rds$
#' @param base_data_dir defaults to cansim_default_data_geo_dir()
#' @returns
#'     True
#' @export
#' @examples
#'   cansim_drop_geo_hard_cache()
#'   cansim_drop_geo_hard_cache(ref_year = 2011)
#'   cansim_drop_geo_hard_cache(ref_year = 2011, boundry = 'fsa', lang = 'en', digital_or_cartographic = 'a', file_type = 'g')
cansim_drop_geo_hard_cache_all <- function(
  base_data_dir = cansim_default_data_geo_dir(),
  hard_cache_pattern = '\\.rds$'
){
  base_data_dir |> 
    fs::dir_ls() |>
    purrr::map(~{
      .x |> 
      fs::dir_ls() |>
       stringr::str_subset(hard_cache_pattern) |>
          unlist()
    }) |>
    unlist() |>
    fs::file_delete()
}

 



#' Copy and rename mismatched StatCan geographic files
#'
#' @param lookingfor The full path to the file your script expected to find.
#' @param files_extracted A character vector of the actual files extracted from the ZIP.
#' @param file_info A list containing parsed StatCan file metadata (including year, language, etc.).
#'
#' @return A character vector containing the paths of the newly copied/standardized files.
rename_non_standard_geo_files <- function(lookingfor, files_extracted, file_info) {
  
  # 1. Identify the target directory and the expected file name base
  target_dir <- dirname(lookingfor)
  expected_base_name <- tools::file_path_sans_ext(basename(lookingfor))
  
  # We will track all the files we successfully copy/create
  new_files_created <- c()
  
  # 2. Iterate through what was actually extracted
  for (extracted_file in files_extracted) {
    #extracted_file = files_extracted[2]
    # Extract extension (e.g., "gml", "tem", "shp")
    file_ext <- tools::file_ext(extracted_file)
    
    # Construct the new "better" file path using the expected prefix and the actual extension
    new_file_name <- paste0(expected_base_name, ".", file_ext)
    new_file_path <- file.path(target_dir, new_file_name)
    
    # Avoid copying a file onto itself if it already matches by some chance
    if (extracted_file == new_file_path) {
      new_files_created <- c(new_files_created, extracted_file)
      next
    }
    
    # 3. Safely copy the file to its new standardized name
    # overwrite = TRUE ensures that if a failed previous run left artifacts, we overwrite them cleanly
    copy_success <- file.copy(from = extracted_file, to = new_file_path, overwrite = TRUE)
    
    if (copy_success) {
      new_files_created <- c(new_files_created, new_file_path)
    } else {
      glue_warning("Failed to copy/standardize file: {extracted_file} to {new_file_path}")
    }
  }
  
  return(new_files_created)
}







#' prov_2_region
#'
#'  The regoin geo files do not actually exist, but the dguid does, so this gererates the regions from the provinces
#' 
#' @param prov_bound an sf object, that is a provincial geo file
#' @param ... Ignored
#' @param ref_year, used to create the dguid defaults to ansim_default_geo_year()
#'
#' @return an sf object with new merged boundries
prov_2_region <- function(prov_bound, ...,  ref_year = cansim_default_geo_year()){

  id_col_nm <- case_when(
      'pruid' %in% colnames(prov_bound) ~'pruid', 
      'pridu' %in% colnames(prov_bound) ~'pridu', 
      .default = NA
  )
  georegion_bound <- 
    prov_bound |> 
  # 1. Isolate the first digit of PRUID to catch the geographic region code
  mutate(region_code = str_sub(!!sym(id_col_nm), 1, 1)) |> 
  
  # 2. Dissolve provincial geometries into regional structures
  group_by(region_code) |> 
  summarise(geometry = sf::st_union(geometry), .groups = "drop") |> 
  
  # 3. Create the parallel fields matching your prov_bound layout
  mutate(
    regename = case_match(region_code,
      "1" ~ "Atlantic Region",
      "2" ~ "Quebec",
      "3" ~ "Ontario",
      "4" ~ "Prairie Region",
      "5" ~ "British Columbia",
      "6" ~ "Territories"
    ),
    regfname = case_match(region_code,
      "1" ~ "Région de l'Atlantique",
      "2" ~ "Québec",
      "3" ~ "Ontario",
      "4" ~ "Région des Prairies",
      "5" ~ "Colombie-Britannique",
      "6" ~ "Territoires"
    ),
    # Combine English / French names to match the 'prname' pattern
    regname = paste(regename, regfname, sep = " / "),
    
    # Structural abbreviations
    regabbr = case_match(region_code,
      "1" ~ "Atl.", "2" ~ "Que.", "3" ~ "Ont.", "4" ~ "Pra.", "5" ~ "B.C.", "6" ~ "Terr."
    ),
    regfabbr = case_match(region_code,
      "1" ~ "Atl.", "2" ~ "Qc", "3" ~ "Ont.", "4" ~ "Pra.", "5" ~ "C.-B.", "6" ~ "Terr."
    )
  ) |>
     mutate(dguid = glue('{clean_year4(ref_year)}A0001{region_code}')) |>
    #rename(geometry = x) |> 
    sf::st_set_geometry("geometry")
  return(georegion_bound)
}



#' prov_2_canada
#'
#'  The canada geo files do not actually exist, but the dguid does, so this gererates the full canada from the provinces
#' 
#' @param prov_bound an sf object, that is a provincial geo file
#' @param ... Ignored
#' @param ref_year, used to create the dguid defaults to ansim_default_geo_year()
#'
#' @return an sf object with new merged boundries
prov_2_canada <- function(prov_bound, ..., ref_year = cansim_default_geo_year()) {
  canada_bound <- 
    prov_bound |> 
    # 1. Dissolve all provincial geometries into a single national polygon
    sf::st_union() |> 
    
    # 2. Wrap it back into an sf dataframe
    sf::st_as_sf() |> 
    
    # 3. Append the parallel layout fields matching the StatCan schema
    mutate(
      can_code = "can",
      canename = "Canada",
      canfname = "Canada",
      
      # Combine English / French names to match the 'prname' pattern
      canname  = paste(canename, canfname, sep = " / "),
      
      # Country level does not have regional sub-abbreviations, 
      # so we keep it cleanly tracked as standard ISO variants or acronyms
      canabbr  = "Can.",
      canfabbr = "Can."
    ) |>
     mutate(dguid = glue('{clean_year4(ref_year)}A000011124')) |>
    rename(geometry = x) |> 
    sf::st_set_geometry("geometry")
  
  return(canada_bound)
}



#' cansim_obtain_geo
#'
#' 
#'   https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/boundary-limites/index-eng.cfm
#' 
#' @param ... Passed to both cansim_data_url_geo_base and geo_boundry_file_name, geo_boundry_file_name_orig, geo_boundry_file_name_tolerance, cansim_geo_read
#' @param base_download_dir
#' @param base_data_dir
#' @returns
#'     A name for the final geo file with directory and extension, in rds format
#' @examples
#'   cansim_obtain_geo()
#'   cansim_obtain_geo(ref_year = 2006)
#'   cansim_obtain_geo(ref_year = 2006, boundry = 'reg')
#'  cansim_obtain_geo(ref_year = 2011, boundry = 'can')
#'    cansim_obtain_geo(ref_year = 2021, boundry = 'can')
#'    cansim_obtain_geo(ref_year = 2021, boundry = 'cef', lang = 'fr')
#'   cansim_obtain_geo(ref_year = 2011, boundry = 'fsa', lang = 'en', digital_or_cartographic = 'a', file_type = 'g')
#' cansim_obtain_geo(ref_year = 2021, boundry = 'rmr', lang = 'fr')
cansim_obtain_geo <- function(
    ..., 
  base_download_dir = cansim_default_download_dir(),
  base_data_dir = cansim_default_data_geo_dir()
){
  base_url <- cansim_data_url_geo_base(...)
  #base_url <- cansim_data_url_geo_base(ref_year = 2016, boundry = 'reg', lang = 'en')
  base_file_name <- geo_boundry_file_name(...)
  #base_file_name <- geo_boundry_file_name(ref_year = 2016, boundry = 'reg', lang = 'en')
  orig_file_name <- geo_boundry_file_name_orig(...)
  #orig_file_name <- geo_boundry_file_name_orig(ref_year = 2016, boundry = 'reg', lang = 'en')
  tolerance_file_name <- geo_boundry_file_name_tolerance(...)
  #tolerance_file_name <- geo_boundry_file_name_tolerance(ref_year = 2016, boundry = 'reg', lang = 'en')
  full_download_file <- fs::path(base_url, paste0(base_file_name, '.zip'))
  cache_dir <- fs::path(base_data_dir, base_file_name)
  full_orig_file_name <- fs::path(cache_dir, orig_file_name )
  full_tolerance_file_name <- fs::path(cache_dir, tolerance_file_name ) 
    



  file_info <- 
        cansim_decode_geo_name(base_file_name)
  ################################
  # Make sure the oritional file is avaliable.
  if ( ( ! file.exists(full_orig_file_name)) &  ( ! file_info$boundry$code %in% c('can', 'reg')) ){
    glue_message('The, origional file `{full_orig_file_name}` was missing. Downloading file from `{full_download_file}`')
    
    files_extracted <- download_extract_zip_geo(url = full_download_file, base_data_dir = base_data_dir)  
    if (! full_orig_file_name %in% files_extracted){
      glue_warning('There was a problem downloading file `{full_download_file}`. to {full_orig_file_name}\n the response from download_extract_zip_geo was {files_extracted |> paste0(collapse = "; ")}, will try to rename problematic file names')
      file_info <- 
        cansim_decode_geo_name(base_file_name)
      files_renamed <- rename_non_standard_geo_files(lookingfor = full_orig_file_name, files_extracted = files_extracted,  file_info = file_info)
      if (! full_orig_file_name %in% files_renamed){
        glue_warning('There was a problem renaming the non standard files, downloaded files from `{full_download_file}`, response from rename_non_standard_geo_files  = [{files_renamed |> paste0(collapse = "; ")}]\n')    
      }
    }
  }


  ################################
  # Make sure the final file name is avaliable
  if (! file.exists(full_tolerance_file_name) ){

    if (file_info$boundry$code %in% c('can', 'reg')){
      glue_message('The, final file `{full_tolerance_file_name}` was missing. converting now, from provincial version of same file.')

      args <- list(...)
      #args <- list(ref_year = 2016, boundry = 'reg', lang = 'en')
      prov_args <- args
      prov_args$boundry <- 'pr_'
      prov_bound <- do.call(cansim_get_geo, prov_args)

      new_bound <- 
      if (file_info$boundry$code == 'can'){
        prov_bound |> prov_2_canada(...)
      } else if (file_info$boundry$code == 'reg'){
        prov_bound |> prov_2_region(...)
      }else{
        glue_stop('the unknown region boundry code was {file_info$boundry$code}')
      }
      fs::dir_create(fs::path_dir(full_tolerance_file_name))
      new_bound |>
        readr::write_rds(full_tolerance_file_name)
    }else {
      glue_message('The, final file `{full_tolerance_file_name}` was missing. converting now, from `{full_orig_file_name}`.')

      geo_df <- cansim_geo_read(full_orig_file_name = full_orig_file_name, ...)
      geo_df_simp <- 
        geo_df |>
        cansim_geo_simplify(...)
      fs::dir_create(fs::path_dir(full_tolerance_file_name))
      geo_df_simp |>
        readr::write_rds(full_tolerance_file_name)
    }
  
    
  }  
  full_tolerance_file_name
}


# ####################################################
# cache_dguid_get() |> count(base_file_name)
# cache_dguid_get() |> count(dguid, sort = TRUE)
# cansim_download_geo2(
#   ref_year = 2021, boundry = 'cma', lang = 'en', digital_or_cartographic = 'a', file_type = 'g'
# )
# cansim_download_geo2(
#   ref_year = 2011, boundry = 'fsa', lang = 'en', digital_or_cartographic = 'a', file_type = 'g'
# )
# https://www12.statcan.gc.ca/census-recensement/2011/geo/bound-limit/files-fichiers/lfsa000a11g_e.zip
# https://www12.statcan.gc.ca/census-recensement/2011/geo/bound-limit/files-fichiers/gfsa000b11g_e.zip

# cache_dguid_get()
# cart_dig <- 'a'
# ft <- 'g'
# boundry_choices |> 
#   sample_n(3) |>
#   purrr::pmap(\(yr, code , name , lang, ...){  
#       curr_lang = lang
#       cansim_get_geo(
#         ref_year = yr, boundry = code, lang = curr_lang, digital_or_cartographic = cart_dig, file_type = ft
#       )
#   }) 

# https://www12.statcan.gc.ca/census-recensement/2011/geo/bound-limit/files-fichiers/gfsa000b11g_e.zip
# https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/boundary-limites/files-fichiers/lfsa000a11g_e.zip`
# |> unlist() |> unique()
#       #cansim_download_geo2()
#       #yr = '2016'
#       #code = 'rmr'
#       #lang = 'fr'
      
#       boundry <- code
#       glue_str <- geo_file_pattern(yr)
#       base_url <- geo_url_base(yr)
#       yr <- str_sub(yr, 3,4)
#       lang = str_sub(lang, 1,1)
#       base_file_name <- glue(glue_str)
#       base_download_dir = cansim_default_download_dir()
    
    
#       full_url <- fs::path(base_url, paste0(base_file_name, '.zip'))
#       local_file <- fs::path(base_download_dir, paste0(base_file_name, '.zip'))
#       download.file(url = full_url, 
#                 destfile = local_file, 
#                 mode = "wb")
    
#       unzip_dir <-  fs::path(base_download_dir, base_file_name)
#       unzip(local_file, 
#         exdir = unzip_dir)
        
#       #file.remove(local_file)
      
    
#       file_extension <- 
#         cansim_decode_geo_name(base_file_name) |> 
#         magrittr::extract2('file_format') |> 
#         stringr::str_extract(pattern = '\\(\\..*\\)') |>
#         stringr::str_remove_all('^\\(|\\)$')
    
#       list.files(unzip_dir)
#       tmp_geo_df <-
#         fs::path(
#           unzip_dir,
#           paste0(
#             base_file_name, 
#             file_extension
#           )    
#         ) |> 
#         sf::st_read() |>
#         clean_names()
        
        
    
#   })




















