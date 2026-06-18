


require(tidygraph)
require(igraph)
require(tibble)
require(dplyr)







# dat <- cansim_get('32-10-0099', language = 'fr')
# dat <- cansim_get('20-10-0085', language = 'en')
# meta = attr(dat, 'metadata')
# meta$dimensions

# dim_id <- cansim_default_dim_id_col(language)
# mem_id <- cansim_default_mem_id_col(language)
# par_id <- cansim_default_parent_id_col(language)

# dat <- cansim_get('32-10-0099', language = 'en')
# dat <- cansim_get('20-10-0085', language = 'en')
# dat_r <- cansim_table_filter_root_vectors(dat)

# dat_r <- dat_r |>  mutate(ref_date = cansim_date_parse(ref_date))

# dat_r |> arrange(desc(ref_date))
# dat_r <- dat_r |> arrange(ref_date)
# cansim_time_plot(dat = dat_r, scales = 'free_y')





#' Find hierarchy paths for dimension members
#'
#' `hierachy_find()` returns full dot-separated hierarchy paths for a single
#' dimension. `hierachys_find()` does the same across all dimensions in a
#' member dataframe. `hierachys_attach()` joins those paths back onto the
#' original member dataframe.
#'
#' @param dim_mem A dataframe containing a member id column and a parent member
#'   id column, as returned by `cansim_get_metadata()$members`.
#' @param ... Passed to `hierachy_find()`.
#' @param sep default is '.'
#' @param language Defaults to `cansim_default_language()`.
#' @param member_id_nm Column name for member ids. Defaults to the
#'   language-appropriate name from StatsCan (`"member_id"` in English,
#'   `"numero_didentification_du_membre"` in French).
#' @param parent_id_nm Column name for parent member ids. Defaults to the
#'   language-appropriate name from StatsCan.
#' @param dimenstion_id_nm Column name for dimension ids. Defaults to the
#'   language-appropriate name from StatsCan.
#'
#' @returns
#' - `hierachy_find()`: a dataframe with columns for the member id and the full
#'   dot-separated hierarchy path (`full_id`).
#' - `hierachys_find()`: the same, plus a column for the dimension id.
#' - `hierachys_attach()`: `dim_mem` with the `full_id` (and dimension id)
#'   columns joined on.
#'
#' @name hierachy_find
#' @export
#'
#' @examples
#' hierachy_find(dim_mem = cansim_get_metadata("18-10-0005")$members |> filter(dimension_id == "1"))
#'
#' hierachys_find(dim_mem = cansim_get_metadata("18-10-0005")$members)
#'
#' hierachys_attach(dim_mem = cansim_get_metadata("98-10-0055")$members)
#' hierachy_find(dim_mem = cansim_get_metadata("98-10-0055")$members |> filter(dimension_id == "1")) |> arrange(member_id)
#' hierachys_attach(dim_mem = cansim_get_metadata("18-10-0005")$members)



#' @rdname hierachy_find
#' @export
hierachy_find <- function(
    dim_mem, 
    ...,
    sep = ".",
    language = cansim_default_language(),
    member_id_nm = cansim_default_mem_id_col(language), 
    parent_id_nm = cansim_default_parent_id_col(language)
){
# 1. Standardize IDs as characters
  dim_mem <- dim_mem |> 
    mutate(
      member_chr = as.character(!!sym(member_id_nm)),
      parent_chr = as.character(!!sym(parent_id_nm))
    )

  # 2. Identify roots and edges
  # Roots are nodes with no parent_id
  root_nodes <- dim_mem |> filter(is.na(parent_chr)) |> pull(member_chr)
  
  # Edges represent the hierarchy
  edges <- dim_mem |> 
    filter(!is.na(parent_chr)) |> 
    select(from = parent_chr, to = member_chr)

  # 3. Create the graph
  graph <- tbl_graph(nodes = tibble(name = unique(dim_mem$member_chr)), edges = edges, directed = TRUE)

  # 4. Extract all paths starting from roots
  # We use a helper to get paths from each root. 
  # Since all_simple_paths(from=x) defaults to finding paths to all other nodes,
  # we manually prepend the root node to the results.
  get_paths <- function(root) {
    # Get all nodes reachable from this root
    targets <- igraph::ego(graph, order = vcount(graph), nodes = root, mode = "out")[[1]]
    targets <- setdiff(names(targets), root) # Exclude the root itself from target list
    
    # Get paths
    paths <- igraph::all_simple_paths(graph, from = root, to = targets, mode = "out")
    
    # Add the root-only path to the list
    c(list(igraph::V(graph)[root]), paths)
  }
  
  paths_list <- purrr::map(root_nodes, get_paths) |> purrr::flatten()

  # 5. Transform to final dataframe
  tibble(
    member_id = purrr::map_chr(paths_list, ~names(tail(.x, 1))),
    full_id = purrr::map_chr(paths_list, ~paste(names(.x), collapse = sep))
  ) |>
    mutate(member_id = as.integer(member_id)) |>
    rename(!!sym(member_id_nm) := member_id)
}





#' @rdname hierachy_find
#' @export
hierachys_find <- function(
    dim_mem, 
    ...,
    language = cansim_default_language(),
    dimenstion_id_nm = if (is_english(language)) {'dimension_id'} else {'numero_didentification_de_la_dimension'}
){
  dim_mem |>
    dplyr::pull(!!sym(dimenstion_id_nm)) |> # Extract the column as a vector
    unique() |>
    purrr::map_dfr(\(i_dim){
      #i_dim = 7
      dim_mem |> 
        filter(!!sym(dimenstion_id_nm) == i_dim) |> 
        hierachy_find(language = language, ...) |>
        mutate(!!sym(dimenstion_id_nm) := i_dim)
    })
}


#' @rdname hierachy_find
#' @export
hierachys_attach <- function(
  dim_mem,
  ...,
  language = cansim_default_language(),  
  dimenstion_id_nm = if (is_english(language)) {'dimension_id'} else {'numero_didentification_de_la_dimension'},
  member_id_nm = if (is_english(language)) {'member_id'} else {'numero_didentification_du_membre'}
){
  dim_mem |>
    dplyr::left_join(
      hierachys_find(dim_mem, language = language, dimenstion_id_nm = dimenstion_id_nm, member_id_nm = member_id_nm, ...),
      by = dplyr::join_by(!!sym(dimenstion_id_nm), !!sym(member_id_nm))
    )
}


