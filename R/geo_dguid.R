

require(tidyr)
require(stringr)
require(readr)
require(dplyr)
require(stringr)
require(tidyr)
require(glue)
require(purrr)



#' is_valid_dguid
#'
#' Determin if a valid dguid 
#' https://www12.statcan.gc.ca/census-recensement/2021/ref/dict/az/definition-eng.cfm?ID=geo055
#' https://www12.statcan.gc.ca/census-recensement/2021/ref/dict/az/definition-eng.cfm?ID=geo027
#' https://www150.statcan.gc.ca/n1/pub/92f0138m/92f0138m2019001-eng.htm
#' @param dguid a DGUID string e.g. "2021A000011124"
#'
#' @returns a vector of boolean values
#'
#' @examples
#'   is_valid_dguid("2021A000011124")  # Canada/PR level
#'   is_valid_dguid("2021S0503935023") # CSD
#' 
is_valid_dguid <- function(dguid) {
  !is.na(dguid) & 
  stringr::str_length(dguid) >= 10 &
  stringr::str_detect(dguid, '^(19|20)\\d{2}[ASCBZ]')
}


extract_dguid_year <- function(dguid) {7
  dplyr::if_else(
    is_valid_dguid(dguid), 
    stringr::str_sub(dguid, 1, 4), 
    NA_character_
  )
}





extract_dguid_type_char <- function(dguid) {
  dplyr::if_else(is_valid_dguid(dguid), stringr::str_sub(dguid, 5, 5), NA_character_)
}


extract_dguid_level_code <- function(dguid) {
  dplyr::if_else(is_valid_dguid(dguid), stringr::str_sub(dguid, 6, 9), NA_character_)
}


extract_dguid_uid <- function(dguid) {
  # everything after the 9-char prefix — the actual geographic identifier
  dplyr::if_else(is_valid_dguid(dguid), stringr::str_sub(dguid, 10), NA_character_)
}
extract_dguid_boundary_file <- function(dguid, ...) {
  schema_code <- extract_dguid_level_code(dguid)
  cansim_boundry_from_schema(schema_code, ...)
}



#' Decode Statistics Canada DGUIDs
#'
#' @description
#' `cansim_decode_dguid` parses a single DGUID string into its component parts: 
#' year, type, schema, UID, and boundary code.
#'
#' `cansim_decode_dguid_attach` takes a data frame containing a DGUID column 
#' and appends the decoded columns to the data frame.
#'
#' @param dguid A character string representing a DGUID.
#' @param ... Additional arguments passed to `extract_dguid_boundary_file`.
#' @param dat A data frame or tibble.
#' @param dguid_col_nm The name of the column in `dat` containing the DGUIDs.
#'
#' @return 
#' `cansim_decode_dguid` returns a tibble with columns: `dguid`, `year`, `type`, 
#' `schema`, `uid`, and `boundry_code`.
#' 
#' `cansim_decode_dguid_attach` returns the original data frame with the 
#' decoded columns appended (prefixed by the original column name).
#'
#' @export
#' @rdname cansim_decode
cansim_decode_dguid <- function(dguid, ...){
  
    dguid = dguid
    year = extract_dguid_year(dguid)
    type = extract_dguid_type_char(dguid)
    schema = extract_dguid_level_code(dguid)
    uid = extract_dguid_uid(dguid) 
    boundry_code = extract_dguid_boundary_file(dguid, ...)
  
  list(  
    dguid = dguid,
    year =year,
    type = type,
    schema = schema,
    uid = uid, 
    boundry_code = boundry_code
  ) |> 
    as_tibble() 
}



#' @export
#' @rdname cansim_decode
cansim_decode_dguid_attach <- function(
  dat, 
  ...,
  dguid_col_nm = 'dguid'
){
  bind_cols(
    dat |>
      select( - !!sym(dguid_col_nm)),
  dat[[dguid_col_nm]]  |>
    cansim_decode_dguid() |>
    rename_all(~{paste0(dguid_col_nm, '_', .x)}) 
  )
}








#' Build a DGuid Maker Utility
#'
#' @description 
#' This function acts as a factory, returning a list containing two specialized 
#' functions: `dguid_maker` and `file_finder`. These are designed to facilitate 
#' the construction and management of Statistics Canada Dissemination Geographic 
#' Unique Identifiers (DGUIDs) for spatial datasets.
#'
#' @details
#' The `dguid_maker` component dynamically appends a `dguid` column to spatial 
#' data frames by interpreting schema definitions and metadata associated with 
#' specific Statistics Canada geographic products. It handles complex identifier 
#' logic, including the resolution of Census Metropolitan Area (CMA) and 
#' Census Agglomeration (CA) schemas.
#'
#' The `file_finder` component provides a lookup mechanism to identify the 
#' appropriate boundary file names based on a given set of DGUIDs, assisting in 
#' mapping data to the correct spatial boundary releases.
#'
#' @return A list containing two functions:
#' \itemize{
#'   \item \code{dguid_maker}: A function that takes a spatial data frame and 
#'     its corresponding file name string, returning the data frame with a 
#'     new `dguid` column.
#'   \item \code{file_finder}: A function that takes a dataset containing 
#'     DGUIDs and a specified language, returning the relevant boundary file names.
#' }
#' 
#' @note 
#' This implementation relies on hardcoded mapping tables for geographic schema 
#' definitions and historical release years. Ensure that the dependency 
#' environment includes `readr`, `dplyr`, `stringr`, `tidyr`, `glue`, and 
#' `purrr`.
build_dguid_maker <- function(){
  # ... function body ...
}
build_dguid_maker <- function(){
  dguid_codes <-
      "A    -   0000    -        -    11124    -    11124    -    CENSUS    -    RECENS.    -    Country    -    Pays
      A    -    0001    -    1    -    PRUID    -    PRIDU    -    CENSUS    -    RECENS.    -    Geographical region of Canada    -    Région géographique du Canada
      A    -    0002    -    2    -    PRUID    -    PRIDU    -    CENSUS    -    RECENS.    -    Province or territory    -    Province ou territoire
      A    -    0003    -    4    -    CDUID    -    DRIDU    -    CENSUS    -    RECENS.    -    Census division    -    Division de recensement
      A    -    0004    -    5    -    FEDUID    -    CEFIDU    -    FED    -    CEF    -    Federal electoral district    -    Circonscription électorale fédérale
      A    -    0005    -    7    -    CSDUID    -    SDRIDU    -    CENSUS    -    RECENS.    -    Census subdivision    -    Subdivision de recensement
      A    -    0006    -    6    -    DPLUID    -    LDIDU    -    CENSUS    -    RECENS.    -    Designated place    -    Localité désignée
      A    -    0007    -    4    -    HR_UID    -    RSSIDU    -    HRBR    -    DLRS    -    Health region    -    Région sociosanitaire
      A    -    0008    -    4    -    HR_UID    -    RSSIDU    -    HRBR    -    DLRS    -    Local health integration network    -    Réseau local d'intégration des services de santé
      A    -    0011    -    3    -    CFSAUID    -    RTACIDU    -    CENSUS    -    RECENS.    -    Forward sortation area    -    Région de tri d'acheminement
      S    -    0500    -    4    -    ERUID    -    REIDU    -    CENSUS    -    RECENS.    -    Economic region    -    Région économique
      S    -    0501    -    4    -    CARUID    -    RARIDU    -    CENSUS    -    RECENS.    -    Census agricultural region    -    Région agricole de recensement
      S    -    0502    -    7    -    CCSUID    -    SRUIDU    -    CENSUS    -    RECENS.    -    Census consolidated subdivision    -    Subdivision de recensement unifiée
      S    -    0503    -    3    -    CMAUID    -    RMRIDU    -    CENSUS    -    RECENS.    -    Census metropolitan area    -    Région métropolitaine de recensement
      S    -    0504    -    3    -    CMAUID    -    RMRIDU    -    CENSUS    -    RECENS.    -    Census agglomeration    -    Agglomération de recensement
      S    -    0505    -    5    -    CMAPUID    -    RMRPIDU    -    CENSUS    -    RECENS.    -    Census metropolitan area part    -    Partie de région métropolitaine de recensement
      S    -    0506    -    5    -    CMAPUID    -    RMRPIDU    -    CENSUS    -    RECENS.    -    Census agglomeration part    -    Partie d'agglomération de recensement
      S    -    0507    -    10    -    CTUID    -    SRIDU    -    CENSUS    -    RECENS.    -    Census tract    -    Secteur de recensement
      S    -    0510    -    4    -    PCUID    -    CPIDU    -    CENSUS    -    RECENS.    -    Population centre    -    Centre de population
      S    -    0511    -    6    -    PCPUID    -    CPPIDU    -    CENSUS    -    RECENS.    -    Population centre part    -    Partie de centre de population
      S    -    0512    -    8    -    DAUID    -    ADIDU    -    CENSUS    -    RECENS.    -    Dissemination area    -    Aire de diffusion
      S    -    0513    -    11    -    DBUID    -    IDIDU    -    CENSUS    -    RECENS.    -    Dissemination block    -    Îlot de diffusion
      S    -    0516    -    8    -    ADAUID    -    ADAIDU    -    CENSUS    -    RECENS.    -    Aggregate Dissemination Area    -    Aire de diffusion aggrégée
      " |>
      I() |>
      readr::read_delim(delim = "   -   ", col_names = c(
        'type', 'schema', 'length', 'col_nm_en','col_nm_fr', 'abbreviation_en', 'abbreviation_fr', 'name_type_en', 'name_type_fr'
      )) |>
      mutate_all(str_squish) |>
      mutate(across(matches('^col_nm_'), str_to_lower))

  # https://www150.statcan.gc.ca/n1/pub/92f0138m/92f0138m2019001-eng.htm
  # Table 2
  # TODO : Ensure years are correct, given updatesin data and no updates in documentation. 
  abbr_yr <- 
    "CENSUS    -    RECENS.    -    Census    -    Recensement    -    2001, 2006, 2011, 2016, 2021    -    2001, 2006, 2011, 2016, 2021
    FED    -    CEF    -    Federal electoral districts redistribution    -    Redécoupage des circonscriptions électorales fédérales    -    2003, 2013    -    2003, 2013
    HRBR    -    DLRS    -    Health region boundary release    -    Diffusion des limites des régions sociosanitaires    -    2003, 2004, 2005, 2006, 2007, 2009, 2011, 2013, 2015, 2017, 2018    -    2003, 2004, 2005, 2006, 2007, 2009, 2011, 2013, 2015, 2017, 2018" |>
    I() |>
      readr::read_delim(delim = "   -   ", col_names = c(
        'abbreviation_en', 'abbreviation_fr', 'name_region_type_en', 'name_region_type_fr','year_en', 'year_fr'
      ))|>
      mutate_all(str_squish) |>
      select(-year_fr) |> rename(year = year_en) |>
      tidyr::separate_longer_delim(year, delim = ", ")

  dgid_maker_lookup <- 
    dguid_codes |>
    inner_join(abbr_yr, by = join_by('abbreviation_en', 'abbreviation_fr')) |>
    mutate(length = as.integer(length)) |>
    mutate(dguid_prefix = paste0(year, type, schema))


  #https://www12.statcan.gc.ca/census-recensement/2011/geo/ref/2006/92-160-072305/2006001/200503081409030112-eng.htm

  cmatype_to_schema <- c(
    "B" = "503",  # CMA
    "D" = "504",  # CA
    "K" = "503"   # CMA (check StatCan docs for K)
  )

  list(
    dguid_maker = function(.geo, .file_nm){
        #.file_nm <- 'gcar000a11g_e'
        #.file_nm <- 'gcma000a11g_e'
        #.file_nm <- 'gcd_000a11g_e'
        #.file_nm <- 'gcsd000a11g_e'
        #.geo <- missing_dguid[[.file_nm]]
        #.file_nm <- names(missing_dguid)[[1]]
        file_info <- cansim_decode_geo_name(.file_nm)
        col_nm_nm = paste0('col_nm_', clean_language2(file_info$lang))
        n_orig_rec <- nrow(.geo)
        file_info
      
      
      
        pruid_id_cols <-
          dgid_maker_lookup |>
          filter(!!sym(col_nm_nm) %in%  colnames(.geo) ) |> 
          filter(col_nm_en == 'pruid') |>
          filter( year  <= file_info$year) |>
          slice_max(year)
        main_id_cols <- 
          dgid_maker_lookup |>
          filter(!!sym(col_nm_nm) %in%  colnames(.geo) ) |> 
          filter(col_nm_en != 'pruid') |>
          filter( year  <= file_info$year) |>
          slice_max(year)# |>
          #slice_max(length)
      
      
        #with_type <- .geo |> as_tibble() |> select(matches('type$')) |> colnames() |> str_remove('type$') |> sort()
        # with_type |> purrr::map_dfr(\(.typ){
        #       col_nm = paste0(.typ, 'type')
        #       .geo |> as_tibble() |> count(!!sym(col_nm))
        #   }) 
        #with_uid <- .geo |> as_tibble() |>  select(matches('uid$'))|> colnames() |> str_remove('uid$') |> sort()

      

      
      
        
      
        final_geo <- 
        if (nrow(main_id_cols) == 1){
          glue_message('`{.file_nm}` has one columns IDS')
          id_col <- main_id_cols[[col_nm_nm]]|> unique()
          .geo_nchar <- 
              .geo |>
              mutate(id_length = nchar(!!sym(id_col)))
          
          .geo_nchar |>
              left_join(
                main_id_cols |>
                  distinct(length, dguid_prefix) ,
                by = join_by(id_length == length )
              ) |>
              mutate(dguid = paste0(dguid_prefix, !!sym(id_col) )) |>
              select(-dguid_prefix, -id_length)        
        } else if (nrow(main_id_cols) == 0){
            glue_message('`{.file_nm}` has no known columns, trying pruid')
            id_col <- pruid_id_cols[[col_nm_nm]] |> unique()
          
            if (length(id_col) != 1){
              glue_stop('{.file_nm} has something wrong with the number of id columns {length(id_col)}')
            }
            .geo_nchar <- 
              .geo |>
              mutate(id_length = nchar(!!sym(id_col)))

          
            .geo_nchar |>
              left_join(
                pruid_id_cols |>
                  distinct(length, dguid_prefix) ,
                by = join_by(id_length == length )
              ) |>
              mutate(dguid = paste0(dguid_prefix, !!sym(id_col) )) |>
              select(-dguid_prefix, -id_length)
        } else if (nrow(main_id_cols) > 1){  
          glue_message('`{.file_nm}` has many columns IDS')
          id_col <- main_id_cols[[col_nm_nm]]|> unique() |> sort()

          if (length(id_col) > 1){
            if (identical(id_col, c("cmapuid",  "cmauid"))){
              id_col <- "cmauid"
            }else if (identical(id_col, c("ccsuid",  "cduid"))){
              id_col <- "ccsuid"
            }else if (identical(id_col, c('ccsuid',  'csduid'))){
              id_col <- "csduid"#, 'ccsuid'    
            }else {

                id_match_pattern <- 
                  if ( is_french(file_info$lang) ){
                  'idu$'
                  } else if ( is_english(file_info$lang) ){
                  'uid$'
                  }else{
                    glue_stop('The language passed in is not supported  file_info$lang = `{file_info$lang}`,  .file_nm = `{.file_nm}`')
                  }
                with_uid <- .geo |> as_tibble() |>  select(matches(id_match_pattern))|> colnames() 
                id_cols_order <- 
                  with_uid |>
                    purrr::map_dfr(\(.id){
                      #.id <- with_uid[[5]]
                      .geo |> 
                        as_tibble() |> 
                        count(!!sym(.id)) |>
                        rename(id := !!sym(.id)) |>
                        mutate(id_col =  .id) |>
                        mutate(id = as.character(id))
                    }) |> 
                    summarise(
                      nn = n(),
                      max_n = max(n), 
                      mean_n = mean(n),
                      .by = id_col
                    ) |>
                    arrange(desc(nn))
                
                id_col <- id_cols_order |> slice_max(nn, n = 1, with_ties = FALSE) |> pull(id_col)
                # main_id_cols <- 
                #     main_id_cols |> 
                #       filter(!!sym(col_nm_nm) == id_col)
                
              
                glue_warning('`{.file_nm}` has many potential columns to use to make dguid but we are unsure which to use. Current id columns are  [{paste0(id_col, collapse = ";")}] ! ')
            }
          }
          correct_id_cols <-  main_id_cols[main_id_cols[[col_nm_nm]] == id_col, ]
          .geo_nchar <- 
              .geo |>
              mutate(id_length = nchar(!!sym(id_col)))          
          if (id_col %in% c('cmauid', 'rmrpidu') ){
            
            id_col_to_use <-id_col[1]
            pr_col_id <- intersect(c('pruid','pridu'), colnames(.geo_nchar))[1]
            typ_col_nm <-  intersect(c('cmatype','rmrgenre'), colnames(.geo_nchar))[1]
            
            # in 2006 cma id column is cmauid but it actually holds cmapuid data
            .geo_nchar <- 
              .geo_nchar |>
                mutate(
                  !!sym(id_col_to_use) := 
                  if_else(
                      id_length == 5 & stringr::str_starts( !!sym(id_col_to_use), as.character(!!sym(pr_col_id))),
                      str_remove(!!sym(id_col_to_use), paste0('^', !!sym(pr_col_id))),
                      as.character(!!sym(id_col_to_use))
                  )
                ) |>
                mutate(id_length = nchar(!!sym(id_col_to_use))) 

            .geo_final <-
              cmatype_to_schema |> 
              purrr::imap_dfr( \(.code, .typ){
                #.typ  = 'B'
                #.code = '503'
                .geo_nchar |>
                  filter(!!sym(typ_col_nm) == .typ) |>
                  left_join(
                    correct_id_cols |>
                    filter(str_detect(schema , .code)) |>
                    distinct(length, dguid_prefix) ,
                    by = join_by(id_length == length )
                    ) |>
                    mutate(dguid = paste0(dguid_prefix, !!sym(id_col) )) |>
                    select(-dguid_prefix, -id_length)  
              })
            if (nrow(.geo_final) !=n_orig_rec ) {
              glue_stop('Error: `{.file_nm}` origionally had `{n_orig_rec}` records but now has `{nrow(.geo_final)}` unable to derive dguid.  id_col = `{id_col}`')
            }
            .geo_final
          }else {
            
            .geo_final <- 
                .geo_nchar |>
                  left_join(
                    correct_id_cols |>
                      distinct(length, dguid_prefix) ,
                    by = join_by(id_length == length )
                  ) |>
                  mutate(dguid = paste0(dguid_prefix, !!sym(id_col) )) |>
                  select(-dguid_prefix, -id_length)  
            
            if (nrow(.geo_final) !=n_orig_rec ) {
              glue_stop('Error: `{.file_nm}` origionally had `{n_orig_rec}` records but now has `{nrow(.geo_final)}` unable to derive dguid.  id_col = `{id_col}`')
            }
            .geo_final
          } 
        }
        final_geo
    },
    file_finder = function(dat, lang = cansim_default_language()){
      lang2 <- clean_language2(lang)
      dat$dguid |> 
        extract_dguid_boundary_file()
        cansim_decode_dguid() |
      cansim_boundry_choices()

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
  )
}
cansim_build_dguid <-build_dguid_maker()$dguid_maker
#build_dguid_maker()$file_finder
