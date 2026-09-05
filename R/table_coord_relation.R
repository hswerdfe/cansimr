
#' CANSIM Table Hierarchy Traversal
#' 
#' These functions allow you to navigate the hierarchical structure of a 
#' `cansim_tibble` by traversing parent, child, or sibling relationships 
#' within a specific dimension.
#'
#' @param dat A `cansim_tibble` object.
#' @param coord A string representing the coordinate ID (e.g., "1.1.1.1.1.1").
#' @param i_dim An integer specifying which dimension index to traverse.
#'
#' @return A `cansim_tibble` filtered to the requested related members.
#' 
#' @export
#' @importFrom stringr str_split_1
#' @importFrom purrr map
#' @importFrom methods is
cansim_table_children <- function(dat, coord, i_dim){
  #coord <- '1.1.1.1.1.1'

  if (! is(dat, 'cansim_tibble')){
    glue_stop('The function `cansim_table_children` can only take an object of type `cansim_tibble`.')
  }


  language = attr(dat, 'language')
  meta = attr(dat, 'metadata')

  mems <-  meta$members
  dim_id <- cansim_default_dim_id_col(language)
  mem_id <- cansim_default_mem_id_col(language)
  par_id <- cansim_default_parent_id_col(language)
  coord_id <- cansim_default_coord_id_col(language)

  
  coord_split <-
    coord |> 
    as.character() |>
    str_split_1('\\.') 

  i_coord <- coord_split[i_dim]

  child_mems <- mems[mems[[dim_id]] %in% i_dim & mems[[par_id]] %in% i_coord,][[mem_id]]

  related_coords_split <- 
    child_mems |> 
      purrr::map(~{
        related_coord <- coord_split
        related_coord[i_dim]  <- .x
        related_coord
      })
  related_coords <- 
    related_coords_split |>
    purrr::map(~{
      .x |> paste0(collapse = '.')
    }) |>
    unlist()
    
  dat <- dat[dat[[coord_id]] %in% related_coords,]


  vec_nm <- cansim_name_vector(meta = meta, language = language, coord = coord)
  dat <- cansim_table_add_filter_string(dat, glue::glue('children of [{vec_nm}]'))
  dat
}



#' @describeIn cansim_table_children Retrieve the parent member of a coordinate.
#' @export
cansim_table_parent <- function(dat, coord, i_dim){

  if (! is(dat, 'cansim_tibble')){
    glue_stop('The function `cansim_table_parent` can only take an object of type `cansim_tibble`.')
  }

  #coord <- '6.1.1.1.1.1'
  language = attr(dat, 'language')
  meta = attr(dat, 'metadata')

  mems <-  meta$members
  dim_id <- cansim_default_dim_id_col(language)
  mem_id <- cansim_default_mem_id_col(language)
  par_id <- cansim_default_parent_id_col(language)
  coord_id <- cansim_default_coord_id_col(language)

  coord_split <-
    coord |>
    str_split_1('\\.') 

  i_coord <- coord_split[i_dim]


  par_mems <- mems[mems[[dim_id]] == i_dim & mems[[mem_id]] == i_coord, ][[par_id]]

  
  related_coords_split <- 
    par_mems |> 
      purrr::map(~{
        related_coord <- coord_split
        related_coord[i_dim]  <- .x
        related_coord
      })
  related_coords <- 
    related_coords_split |>
    purrr::map(~{
      .x |> paste0(collapse = '.')
    }) |>
    unlist()
    
  dat <- dat[dat[[coord_id]] %in% related_coords,]  
  
  vec_nm <- cansim_name_vector(meta = meta, language = language, coord = coord)
  

  dat <- cansim_table_add_filter_string(dat, glue::glue('parents of [{vec_nm}]'))

  dat

}





#' @describeIn cansim_table_children Retrieve the siblings of a coordinate.
#' @export
cansim_table_sibbling <- function(dat, coord, i_dim){


  if (! is(dat, 'cansim_tibble')){
    glue_stop('The function `cansim_table_sibling` can only take an object of type `cansim_tibble`.')
  }

  #coord <- '6.1.1.1.1.1'
  language = attr(dat, 'language')
  meta = attr(dat, 'metadata')

  mems <-  meta$members
  dim_id <- cansim_default_dim_id_col(language)
  mem_id <- cansim_default_mem_id_col(language)
  par_id <- cansim_default_parent_id_col(language)
  coord_id <- cansim_default_coord_id_col(language)

  coord_split <-
    coord |>
    str_split_1('\\.') 

  i_coord <- coord_split[i_dim]


  par_mems <- mems[mems[[dim_id]] == i_dim & mems[[mem_id]] == i_coord, ][[par_id]]
  sib_mems <- mems[mems[[dim_id]] == i_dim & mems[[par_id]] %in% par_mems, ][[mem_id]]
  
  related_coords_split <- 
    sib_mems |> 
      purrr::map(~{
        related_coord <- coord_split
        related_coord[i_dim]  <- .x
        related_coord
      })
  related_coords <- 
    related_coords_split |>
    purrr::map(~{
      .x |> paste0(collapse = '.')
    }) |>
    unlist()
    
  dat <- dat[dat[[coord_id]] %in% related_coords,]    


  vec_nm <- cansim_name_vector(meta = meta, language = language, coord = coord)
  
  dat <- cansim_table_add_filter_string(dat, glue::glue('siblings of [{vec_nm}]'))

  dat
}



is_relation <- function(relation, possible_relations){
  length(intersect(relation ,  possible_relations )) > 0
}
is_sibbling <- function(relation, possible_relations = c('sibbling', 'sister', 'brother') ){
  is_relation(relation , possible_relations) 
}
is_parent <- function(relation, possible_relations = c('parent' , 'father', 'mother')){
  is_relation(relation , possible_relations) 
}
is_child <- function(relation, possible_relations = c('child' , 'children', 'son', 'daughter')) {
  is_relation(relation , possible_relations) 
}


#' @describeIn cansim_table_related Retrieve the siblings of a coordinate.
#' @export
cansim_table_related <- function(dat, coord, i_dim, relation = c('sibbling', 'parent', 'children')){
  
  bind_rows(
    if (is_sibbling(relation)){
      cansim_table_sibling(dat = dat, coord = coord, i_dim = idim) |>
        mutate(relation = 'sibbling')
    }
    ,
    if (is_parent(relation)){
      cansim_table_parent(dat = dat, coord = coord, i_dim = idim) |>
        mutate(relation = 'partent')
    }
    ,
    if (is_child(relation)){
      cansim_table_children(dat = dat, coord = coord, i_dim = idim) |>
        mutate(relation = 'child')
    }
  ) |>
    distinct()
}








