
require(tidyr)
require(dplyr)
require(glueDo)
require(arrow)
require(janitor)
require(cansim)
require(tidyselect)
require(readr)
require(purrr)
# data.R
# cansim_get
# cansim_gets
# cansim_pivot_*
# cansim_crosswalk_join
# cansim_table_needs_pivot
# cansim_delim_default





#' Retrieve Statistics Canada Data Tables
#'
#' @description
#' `cansim_get` is the primary interface for importing data from Statistics Canada (CANSIM) 
#' tables. It handles the complete lifecycle of data retrieval: checking the local 
#' cache, downloading the raw data (if necessary), performing parquet conversion, 
#' and attaching relevant metadata, hierarchies, and geographic summaries.
#'
#' @param cansimTableNumber String. The specific Statistics Canada table ID (e.g., '13-10-0418').
#' @param language String. The language for the data and metadata. Defaults to `cansim_default_language()`. 
#'     Supports 'english', 'french', 'en', or 'fr'.
#' @param ... Additional arguments passed to [cansim_data_extracted_to()].
#' @param attach_metadata Logical. If `TRUE` (default), attaches the table metadata as an attribute.
#' @param attach_metadata_hierachy Logical. If `TRUE` (default), attaches member hierarchy information to the metadata.
#' @param attach_dguid_summary Logical. If `TRUE` (default), attempts to decode and summarize DGUID 
#'     information if the column exists in the dataset.
#' @param return_class String. The class to assign to the returned object. Defaults to 'cansim_tibble'.
#'
#' @return A `tibble` (or specified `return_class`) containing the requested data. 
#'     Metadata is attached as an attribute to the object.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Standard usage
#' df <- cansim_get(cansimTableNumber = '13-10-0418', language = 'english')
#'
#' # Retrieving French data, 
#' # Note #'98-10-0055' is large and comes in a wide format, cansim_get will try to pivot it but this proccess in not perfect
#' df_fr <- cansim_get('98-10-0055', language = 'fr')
#' 
#' cansim_get(cansimTableNumber = '38100187', language = 'fr')
#' 
#' 
#' cansim_get(cansimTableNumber = '18-10-0005')
#' }

#' cansim_get
#'    One of the main intended for use functions
#'    will return a dataframe of the data requested.
#'    Downloading and caching it if needed.
#' @param cansimTableNumber a camsim table number
#' @param language Either English or French
#' @param ... passed to cansim_data_extracted_to
#'
#' @return
#'    dataframe of requested data
#' @export
#'
#' @examples
#'    d <- cansim_get(cansimTableNumber = '98-10-0055', language = 'fr')
#'    x = cansim_get(cansimTableNumber=  '13-10-0418', language = 'french')
#'    val <- cansim_get(cansimTableNumber=  '13-10-0418', language = 'english')
#'    cansim_get(cansimTableNumber=  '13-10-0420', language = 'english')
#'    cansim_get(cansimTableNumber=  '17-10-0060', language = 'english')
#'    x <-cansim_get(cansimTableNumber = '18-10-0005')
#'     cansim_get(cansimTableNumber = '98-10-0131')
#'     cansim_get('18-10-0005', 'fr')
#'    cansim_get(cansimTableNumber = '98-10-0055', language = 'fr')
#'     cansim_get(cansimTableNumber = '38100187', language = 'fr')
cansim_get <- function(
    cansimTableNumber, 
    language = cansim_default_language(), 
    ...,
    attach_metadata = TRUE,
    attach_metadata_hierachy = TRUE,
    attach_dguid_summary = TRUE,
    return_class = 'cansim_tibble'
  ){
  
  glue_print('cansim_get ... cansimTableNumber={cansimTableNumber}, language = {language}')
  
  
  full_dir <- cansim_data_extracted_to(cansimTableNumber = cansimTableNumber,language = language, ...)
  file_name <- cansim_dir_to_csv_file(full_dir)
  meta_data_file_name <- cansim_dir_to_meatadata_file(full_dir)
  file_name_parquet <- cansim_dir_to_parquet_file(full_dir)

  if ( ! file.exists(fs::path(full_dir,file_name_parquet))){
      glue_message('Could not find file for table=`{cansimTableNumber}`, lang=`{language}`, missing File = `{fs::path(full_dir,file_name_parquet)}` Downloading zip, extracting, and converting... Now...')
      #cansim_download(cansimTableNumber = '98100055', language = 'english')
      #cansim_download(cansimTableNumber = '17100060', language = 'english')
      #cansim_download(cansimTableNumber = '13100418', language = 'english')
      #cansim_download(cansimTableNumber = '13100418', language = 'fr')
      cansim_download(cansimTableNumber = cansimTableNumber, language =language)
  }
  
  
  glue_print('Reading File from full_dir = {full_dir}/{file_name_parquet}')
  
  dat <- 
    fs::path(full_dir,file_name_parquet) |>
    arrow::read_parquet()

  dat <- 
    if (cansim_table_needs_pivot(dat)){
      glueDo::glue_message('The table `{cansimTableNumber}`, needs to be pivoted we think. these are the origional columns before pivot. ({paste(colnames(dat), collapse = ", ")})')
      dat |>
        cansim_pivot_value_symbols()
    }else{
      dat
    }
  if (! is.null( return_class)){
    class(dat) <- c("cansim_tibble", class(dat))
  }
  if (attach_metadata){
    meta <- cansim_get_metadata(cansimTableNumber, language = language, ...)
    if (attach_metadata_hierachy){
      meta$members <- meta$members |> hierachys_attach(language = language)
    }
    attr(dat, "metadata") <- meta
    attr(dat, "language") <- clean_language2(language)
  }

  

  if (attach_dguid_summary){
    if ('dguid' %in% colnames(dat)){
      dguid_summary <-
        dat[['dguid']] |> 
          unique() |> 
          cansim_decode_dguid() |>
          count(year, type, schema ,boundry_code) 

      attr(dat, "dguid_summary") <- dguid_summary
    }else{
      glue_warning('warning could not attach dguid summary to cansim table `{cansimTableNumber}`, language = `{language}`. because column does not exist. columns are  [{paste0(  colnames(dat), collapse = ", ")}]')
    }
      
  }
  dat
}

#' Filter CANSIM Data Tables
#'
#' @description
#' Applies `dplyr::filter` operations to a CANSIM tibble while tracking the 
#' filter history in the object's attributes. This allows for auditing how a 
#' dataset was subset during the data analysis process.
#'
#' @param dat A CANSIM tibble with metadata attached (typically from [cansim_get()]).
#' @param ... Logical predicates defined in terms of the variables in `dat`. 
#'     Multiple conditions are combined with '&'.
#' @param boundary_type Optional string. If provided, applies an additional 
#'     filter based on the DGUID boundary type.
#'
#' @return A filtered tibble with an updated `"filters"` attribute containing 
#'     the history of applied filter expressions.
#' @export
#'
#' @examples
#' \dontrun{
#' dat <- cansim_get(cansimTableNumber = '38100187', language = 'en')
#' 
#' # Applying multiple filters
#' dat_f <- dat |> 
#'   cansim_table_filter(geo == 'Canada, large contiguously settled areas') |>
#'   cansim_table_filter(stringr::str_detect(urban_vegetation_cover, 'Vegetation')) 
#' 
#' # View the filter history
#' attr(dat_f, "filters")
#' }
cansim_table_filter <- function(dat, ..., boundary_type = NULL) {
  # 1. Capture the expressions passed in ...
  filters <- enquos(...)
  
  # 2. Apply the dynamic filters
  dat <- dat %>%
    filter(!!!filters) 
  
  # 3. Handle boundary_type if provided
  if (!is.null(boundary_type)) {
    dat <- dat |>
      filter(extract_dguid_boundary_file(dguid) == boundary_type)
  }
  
  # 4. Extract text representations
  new_filter_strings <- purrr::map_chr(filters, quo_text)
  if (!is.null(boundary_type)) {
    new_filter_strings <- c(new_filter_strings, list(boundary_type = boundary_type))
  }
  
  dat <- cansim_table_add_filter_string(dat, new_filter_strings)
  
  return(dat)
}



#' Retrieve the Original Unfiltered CANSIM Table
#'
#' @description
#' Takes a filtered CANSIM tibble and re-downloads the original, unfiltered 
#' version of that dataset using the metadata stored within the object. 
#' Useful for resetting a data pipeline or comparing filtered results against 
#' the full population.
#'
#' @param dat A CANSIM tibble (filtered or unfiltered) with metadata attached.
#' @param ... Additional arguments passed directly to [cansim_get()].
#'
#' @return A fresh, unfiltered `cansim_tibble` containing the original data.
#' @export
#'
#' @examples
#' \dontrun{
#' dat <- cansim_get('13-10-0420', , language = 'en')
#' dat_f <- dat |> cansim_table_filter(marital_status_of_mother == 'Total, marital status of mother', uom == 'Number')
#' 
#' # Reset to the full, original table
#' dat_new <- cansim_get_fulltable(dat_f, language = 'fr')
#' identical(nrow(dat_new), nrow(dat)) # Should be TRUE
#' }
cansim_get_fulltable <- function(
  dat, 
  ...,
  language = attr(dat, "language") 
){
   md <- attr(dat, "metadata") 
   language_orig <- attr(dat, "language") 
  cansimTableNumber <- 
  if (is_french( language_orig )){
      md$info$numero_didentification_du_produit
  }else if (is_english(language_orig)){
    md$info$product_id
  }else{
    glue_stop('in cansim_get_fulltable the language is not english or french, it is `{language_orig}`.')
  }

  args <- list(...)
  if ( ! is_same_language(language, language_orig)){
    glue_message('a value for language (`{language}`) was passed into cansim_get_fulltable, the origional language was `{language_orig}`. looking for table`{cansimTableNumber}`, we will be getting the other language {language}')
  }
  
  args$cansimTableNumber = cansimTableNumber  
  args$language  = language  
  purrr::exec(cansim_get, !!!args)
}
  




#' Retrieve and Parse CANSIM Metadata
#'
#' Retrieves metadata for a specified CANSIM table. If the metadata file is 
#' not found locally, the function triggers a download and extraction process 
#' before reading and parsing the file into a list of structured dataframes.
#'
#' @param cansimTableNumber Character. The CANSIM table number (e.g., "98-10-0055").
#' @param language Character. The language of the metadata requested. Defaults to 
#'   `cansim_default_language()`. Options include "english"/"en" or "french"/"fr".
#' @param ... Additional arguments passed to [cansim_data_extracted_to()].
#'
#' @return A named `list` containing parsed metadata dataframes (e.g., `info`, 
#'   `dimensions`, `members`, `symbol`, `survey`, `subject`, `note`, `correction`).
#' 
#' @details 
#' The function parses the metadata file by splitting it into chunks based on 
#' empty lines, detecting the appropriate header, and converting the content into
#' clean dataframes using [janitor::clean_names()].
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Retrieve metadata for a specific table
#' meta <- cansim_get_metadata(cansimTableNumber = '98-10-0055')
#' 
#' # Access specific metadata components
#' dimensions <- meta$dimensions
#' members <- meta$members
#' 
#' # Retrieve metadata in French
#' meta_fr <- cansim_get_metadata(cansimTableNumber = '98-10-0055', language = 'fr')
#' 
#'    cansim_get_metadata(cansimTableNumber = '98-10-0055')
#'    cansim_get_metadata(cansimTableNumber = '98-10-0055', language = 'fr')
#'    cansim_get_metadata(cansimTableNumber=  '13-10-0418', language = 'french')
#'    cansim_get_metadata(cansimTableNumber=  '13-10-0418', language = 'english')
#'    cansim_get_metadata(cansimTableNumber=  '13-10-0420', language = 'english')
#'    cansim_get_metadata(cansimTableNumber=  '17-10-0060', language = 'english')
#'    cansim_get_metadata(cansimTableNumber = '18-10-0005')
#'    cansim_get_metadata('18-10-0005', 'fr')
#'    cansim_get(cansimTableNumber = '98-10-0055', language = 'fr')#' 
#' }
cansim_get_metadata <- function(
    cansimTableNumber, 
    language = cansim_default_language(), 
    ...
){
  full_dir <- cansim_data_extracted_to(cansimTableNumber = cansimTableNumber,language = language, ...)
  file_name <- cansim_dir_to_csv_file(full_dir)
  meta_data_file_name <- cansim_dir_to_meatadata_file(full_dir)
  file_name_parquet <- cansim_dir_to_parquet_file(full_dir)


  if ( ! file.exists(fs::path(full_dir,meta_data_file_name))){
      glue_message('Could not find meatadata file for table=`{cansimTableNumber}`, lang=`{language}`, missing File = `{fs::path(full_dir,meta_data_file_name)}` Downloading zip, extracting, and converting... Now...')
      cansim_download(cansimTableNumber = cansimTableNumber, language =language)
  }
  
  
  glue_print('Reading File from full_dir = {full_dir}/{meta_data_file_name}')

  all_lines <- 
    full_dir |> 
      fs::path(meta_data_file_name) |> 
      readr::read_lines()
  
  
  curr_delim <- cansim_delim_default(language)


  empty_lines <- which(all_lines == "")
  starts <- c(1, empty_lines + 1)
  ends   <- c(empty_lines - 1, length(all_lines))

  valid <- starts <= ends
  starts <- starts[valid]
  ends <- ends[valid]  

  

  meta<-
    purrr::map2(
          starts,
          ends,
        \(.st,.ed){
            # .st = starts[1]
            # .ed = ends[1]
            first_line <- all_lines[.st:.ed][[1]]
            if ( ! stringr::str_detect(first_line, curr_delim)){
                  .st <- .st + 1
            }
            dat_raw <- 
              readr::read_delim(
                I(all_lines[.st:.ed]), 
                delim = curr_delim, 
                col_names = TRUE,
                show_col_types = FALSE
              ) 
            probs <- problems(dat_raw)
            if (nrow(probs) > 0) {
              glue_message("Parse problems in chunk at lines {.st}-{.ed}: file {meta_data_file_name}")
              print(probs)
            }
            dat_raw |>
              janitor::clean_names() 
        })
  
  list(info = \(.dat){colnames(.dat)[[1]] %in% c('cube_title', 'titre_du_cube')}, 
    dimensions = \(.dat){colnames(.dat)[[1]] %in% c('dimension_id', 'numero_didentification_de_la_dimension')},
    members = \(.dat){length(intersect(colnames(.dat), c('member_id', 'numero_didentification_du_membre')))> 0 }, 
    symbol = \(.dat){colnames(.dat)[[2]] %in% c('Symbol', 'symbole') },
    survey = \(.dat){colnames(.dat)[[1]] %in% c('survey_code', 'code_denquete') },
    subject = \(.dat){colnames(.dat)[[1]] %in% c('subject_code', 'code_du_sujet') },
    note = \(.dat){colnames(.dat)[[1]] %in% c('note_id', 'numero_didentification_de_la_note') },
    correction = \(.dat){colnames(.dat)[[1]] %in% c('correction_id', 'numero_didentification_de_la_correction') }
  ) |> purrr::map(\(.func){
      purrr::detect(meta, .func)
  })
}







#' cansim_get_cube_info
#'
#'  returns info for all the cubes
#'
#' @param language defaults to  cansim_default_language()
#'
#' @returns
#' @export
#'
#' @examples
#'    cansim_get_cube_info(language = 'en')
#'    cansim_get_cube_info(language = 'fr')$subject |> count(name)
cansim_get_cube_info <- function(language = cansim_default_language()){
  cubes <- 
    cansim::list_cansim_cubes() |> 
    janitor::clean_names()
  



  col_pattern <- 
    if(is_english(language) ){'_en$'
    }else if (is_french(language) ){'_fr$'
    }else {stop()}
  
  
  cubes |> select(matches('dim'))
  
  cubes_lang <- 
    cubes |>
    dplyr::select(cansim_table_number, tidyselect::matches(col_pattern)) |>
    dplyr::rename_all(~{stringr::str_remove(.x , col_pattern)})

  
  
  cubes_generic <-   
    cubes |>
    dplyr::select(-tidyselect::matches('_(en|fr)$')) 
  
  info_dat <- 
    dplyr::full_join(
      cubes_lang,
      cubes_generic,
      by = join_by(cansim_table_number)
    ) |> 
    dplyr::rename_all(~{stringr::str_remove(.x, '^cube_')}) |>
    dplyr::relocate(survey_code ,.before = survey ) |>
    dplyr::relocate(subject_code  ,.before = subject) #|> 
    #mutate(days_covered = difftime(cube_end_date, cube_start_date, units = "days" )) |>
    #mutate(days_old = difftime(Sys.time(), release_time        , units = "days")) |>
    
    x <- 
    cubes |>
    dplyr::select(cansim_table_number, tidyselect::matches('dimension_name_(en|fr)$')) |>
    pivot_longer(
        cols = tidyselect::matches('dimension_name_(en|fr)$'),
        names_to = "lang",
        values_to = 'name',
        names_pattern = "dimension_name_(en|fr)$"
      ) |>
    tidyr::separate_rows(name , sep = ",") |>
    mutate(name = str_squish(name)) |>
    tidyr::extract(col = name  , into = c("name2", "bracket"), 
                   regex = "^(.*?)(?:\\s*\\((.+)\\))?$", 
                   convert  = TRUE, remove = FALSE) |>
      count(lang, name2, sort = TRUE)
  
      x |> 
        anti_join(
          x |> filter(name2 == 'Geography') |> distinct(cansim_table_number) ,
          by = 'cansim_table_number'
        ) |> 
        distinct(cansim_table_number) |> print(n = 1000)
    
        dat <- cansim_get('37-10-0202')
        md <- cansim_get_metadata('37-10-0202')
  |>
      filter(bracket != '') |>
      count(name2, bracket, sort = TRUE) |>
      View()
  

  cubes_dim <- 
    info_dat |> 
    dplyr::select(cansim_table_number,  dimension_name ) |>
    tidyr::separate_rows(dimension_name , sep = ",") |>
    dplyr::mutate(dimension_name  = str_squish(dimension_name )) |>
    tidyr::extract(col = dimension_name  , into = c("name", "number"), 
                   regex = "^(.*?)(?:\\s*\\((\\d+)\\))?$", convert  = TRUE) |>
    dplyr::distinct()
  
  
  cubes_dim |> 
    filter(str_detect(clean_name(name) ,'^age.*15.*'))
    
    mutate(name = clean_name(name)) |>
    count(name, sort = TRUE) |>
    View()

  
  subject_dat <- 
    info_dat |> 
    distinct(cansim_table_number, subject_code , subject) |>
    #filter(str_detect(subject_code , ',')) |>
    mutate(subject_code = str_split(subject_code, ','), subject = str_split(subject, ';')) |>
    unnest(c(subject_code, subject)) |>
    mutate_all(~{str_squish(.x)})  |>
    #distinct(subject_code , subject) |>
    mutate(subject_code = insert_slashes(subject_code)) |> 
    mutate(
      subject_code = map(str_split(subject_code, '/'), ~{paste(seq(1, length(.x))  , .x, sep =  '_')}),
      subject = str_split(subject, '/')
      
    ) |>
    unnest(cols = c(subject_code, subject)) |>
    tidyr::extract(col = subject_code, into=c('code_level', 'code'), regex = '^([0-9]+)_([0-9]+)$' )  |>
    rename(name := subject) |> 
    distinct()
  
  

  survey_dat <- 
    info_dat |>
    distinct(cansim_table_number, survey_code ,survey) |>
    mutate(survey_code = str_split(survey_code, ',') , 
           survey = str_split(survey, ';')
          ) |>
    unnest(c(survey_code, survey)) |>
    mutate_all(~{str_squish(.x)}) |>
    rename(code := survey_code, name := survey) |>
    distinct() 

  
  
  
  
  info_dat <- 
      info_dat |> 
      select(-subject_code , -subject, - survey_code, -survey, -dimension_name)
  
  
  list(
    info =info_dat,
    dim = cubes_dim,
    survey = survey_dat,
    subject = subject_dat
  )
}

# # 
# # distinct(name) |> View()
# # Visible minority group
# # Visible minority status
# # Visible minority

# #' cansim_get_info
# #'
# #' @param cansimTableNumber  a table number 
# #' @param language  defaults to cansim_default_language()
# #'
# #' @returns
# #' @export
# #'
# #' @examples
# #'     cansim_get_info("10-10-0004")
# #'     cansim_get_info("10-10-0004", 'fr')
# #'     cansim_get_info(cansimTableNumber = "17-10-0060")
# cansim_get_info <- function(cansimTableNumber, language = cansim_default_language()){
#   cube_info <- cansim_get_cube_info(language = language)
  
#   cube_info |>
#     imap(~{
#       .x |> 
#         filter(cansim_table_number  == cansimTableNumber)
#     })
# }




#' cansim_gets
#'     returns a named list of dataframes
#' @param cansimTableNumbers vector of table numbers that will be passed along to cansim_get and cansim_get_info, and used as names in the returned list
#' @param ... passed to  cansim_get
#'
#' @returns
#' @export
#'     returns a named list of dataframes, with info about the dataframe in 'dat', and 'info' names
#' @examples
#'    cansim_gets(cansimTableNumbers=  c('13-10-0418', '17-10-0060'))
#'    cansim_gets(cansimTableNumbers=  c('13-10-0418', '13-10-0420','17-10-0060'))
#'    cansim_gets(cansimTableNumbers=  c('13-10-0418', '13-10-0420','17-10-0060'), language = 'french')
#' 
cansim_gets <-function(cansimTableNumbers, ...){
  #cansimTableNumbers = c('13-10-0418', '13-10-0420','17-10-0060')
  
  cansimTableNumbers |>
    purrr::set_names() |>
    purrr::map(\(.x){
      list(
        dat = cansim_get(cansimTableNumber = .x, ...),
        meatadata = cansim_get_metadata(cansimTableNumber = .x, ...),
        #info = cansim_get_info(cansimTableNumber = .x, ...),
        nmbr = .x
        )
      })
}


