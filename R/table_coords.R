


cansim_table_add_filter_string <- function(dat, new_filter_strings){


  # Get existing filters (default to empty list)
  # Storing as a list ensures they remain separate and preserved
  existing_filters <- attr(dat, "filters") %||% list()
  
  # Append new filters to the list
  # Using c() on a list adds elements rather than concatenating strings
  attr(dat, "filters") <- c(existing_filters, as.list(new_filter_strings))  
  dat
}



#' Filter CANSIM data by coordinate position
#'
#' Filters a CANSIM dataset by specifying allowed values at one or more
#' coordinate positions. Coordinates are dot-delimited strings (e.g.
#' \code{"1.2.3"}); each \code{coord_N} argument targets the Nth position.
#'
#' @param dat A CANSIM data frame with a \code{language} attribute and a
#'   coordinate ID column resolvable via \code{cansim_default_coord_id_col()}.
#'   Defaults to \code{dat_full}.
#' @param ... Named filtering arguments of the form \code{coord_N = value},
#'   where \code{N} is a positive integer indicating the coordinate position
#'   and \code{value} is a scalar or vector of allowed values (coerced to
#'   character). Arguments not matching \code{coord_N} are ignored.
#'
#' @return A filtered subset of \code{dat} containing only rows whose
#'   coordinate string has the specified value(s) at each requested position.
#'
#' @examples
#' # Keep only rows where position 1 is "1" and position 5 is "1" or "2"
#' cansim_filter_by_coords(dat_full, coord_1 = 1, coord_5 = c(1, 2))
#'
#' @export
cansim_filter_by_coords <- function(dat, ...){
  language = attr(dat, 'language')
  #meta = attr(dat, 'metadata')
  
  coord_id <- cansim_default_coord_id_col(language)

  all_args <- list(...)

  # all_args <- list(
  #   coord_1 = 1,
  #   coord_5 = 2,
  #   skip = 4,
  #   coord_5 = c(1,2)
  # )
  
  coord_args <- 
    all_args[
      all_args |>
        names() |>
        str_detect('^coord_[0-9]+$') 
    ]
  
  

  
  dat_coords <- 
    dat[coord_id]|>  
      rename(coord := !!sym(coord_id)) |>
      #distinct() |> 
      #sample_n(20) |> 
      separate_wider_delim(
        cols = coord,
        delim = ".",
        names_sep = "_",
        cols_remove = FALSE
      )
  
  dat_coords_filtered <- 
    purrr::reduce2(
      .x = coord_args,
      .y = names(coord_args),
      .f = function(.df, .val, .col) {
        .df |> 
          dplyr::filter(!!sym(.col) %in% as.character(.val))
      },
      .init = dat_coords
    )
  
  dat |>
    inner_join(
      dat_coords_filtered |> select(coord_coord),
      by = join_by(!!sym(coord_id) == 'coord_coord')
    )
}

#' Filter a CANSIM table for root vectors
#'
#' Filters a `cansim_tibble` to include only observations corresponding to 
#' root vectors. A root vector is defined as an observation that does not have 
#' a parent member across any of the dimensions (e.g., "Canada" instead of "Ontario", 
#' or "All ages" instead of "15 to 24 years").
#'
#' @param dat A `cansim_tibble` object as returned by [cansim::get_cansim()].
#'
#' @return A `cansim_tibble` filtered to contain only the root level 
#'   observations for every dimension.
#'
#' @details 
#' The function inspects the metadata attributes of the provided object to identify
#' which members lack a parent ID. It then reconstructs the coordinate strings 
#' representing the intersection of these root members and filters the original 
#' data to match these coordinates.
#'
#' @importFrom dplyr filter arrange select group_by summarise
#' @importFrom purrr reduce2
#' @importFrom tidyr crossing unite
#' @importFrom tibble tibble
#' @importFrom methods is
#' @export
#'
#' @examples
#' \dontrun{
#' library(cansim)
#' data <- cansim_get("34-10-0005")
#' root_data <- cansim_table_filter_root_vectors(data)
#' }
cansim_table_filter_root_vectors <- function(dat){

  if (! is(dat, 'cansim_tibble')){
    glue_stop('The function `cansim_table_filter_root_vectors` can only take an object of type `cansim_tibble`.')
  }
  language = attr(dat, 'language')
  meta = attr(dat, 'metadata')

  dim_id <- cansim_default_dim_id_col(language)
  mem_id <- cansim_default_mem_id_col(language)
  par_id <- cansim_default_parent_id_col(language)
  coord_id <- cansim_default_coord_id_col(language)

  coords <- 
    meta$members |>
      filter(is.na(!!sym(par_id))) |>
      arrange(!!sym(dim_id)) |>
      select(!!sym(dim_id), !!sym(mem_id)) |>
      group_by(!!sym(dim_id)) |>
      summarise(members = list(!!sym(mem_id)), .groups = "drop") |>
      { \(d) purrr::reduce2(
          d[[dim_id]][-1],
          d$members[-1],
          \(acc, dim, mems) tidyr::crossing(acc, !!sym(as.character(dim)) := mems),
          .init = tibble::tibble(!!sym(as.character(d[[dim_id]][[1]])) := d$members[[1]])
        )
      }() |>
      tidyr::unite("coordinate", everything(), sep = ".")
  dat <- dat |> filter(!!sym(coord_id) %in% coords$coordinate)
  dat <- cansim_table_add_filter_string(dat, 'Filter root vectors only')
  dat
}

cansim_name_vector <- function(meta, language, coord){
  mems <- meta$members
  dims <- meta$dimensions
  dim_id <- cansim_default_dim_id_col(language)
  mem_id <- cansim_default_mem_id_col(language)
  par_id <- cansim_default_parent_id_col(language)
  coord_id <- cansim_default_coord_id_col(language)
  mem_nm <- cansim_default_member_name_col(language)
  dim_nm <- cansim_default_dimension_name_col(language)
  
  coord |> 
    as.character() |>
    str_split_1('\\.') |>
    purrr::imap(~{
      .mem_nm <- mems[mems[[dim_id]] == .y & mems[[mem_id]] == .x,][mem_nm]
      .dim_nm <- dims[dims[[dim_id]] == .y,][dim_nm]
      glue::glue('{.dim_nm}={.mem_nm}')
    }) |>
      paste0(collapse = '; ') 
}

