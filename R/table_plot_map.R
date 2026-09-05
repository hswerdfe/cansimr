

cansim_plot_map <- function(
  dat,
    meta = attr(dat, 'metadata'), 
    curr_lang = attr(dat, 'language'),
    val_col_nm = cansim_default_value(curr_lang),
    time_col_nm = cansim_default_ref_date(curr_lang),
    high_val_color = "#E02D2A", # Red for lower values
    low_val_color = "#FFFFFF" # White for higher values    
){
  # dat_root <- cansim_get(cansimTableNumber, language = 'fr') |> cansim_table_filter_root_vectors() 
  # coord <- dat_root[[cansim_default_coord_id_col('fr')]] |> unique() |> sample(1)
  # dat <- dat_root |> cansim_get_fulltable() |> cansim_table_children(coord = coord, i_dim = 1)

  dat[[time_col_nm]] <- 
    cansim_date_parse(dat[[time_col_nm]])

  dat_geo <- 
    dat |>
    attach_geo_to_dguids()

  dat_geo_sf <- sf::st_as_sf(dat_geo, sf_column_name = 'geometry')

  if (length(unique(dat_geo_sf[[time_col_nm]])) > 1){
    times <- unique(dat_geo_sf[[time_col_nm]]) |> paste0(collapse = ', ')
    glue_warning('Trying to map multiple times,  [{times}], we will filter for the most recent date.')

    dat_geo_sf <- 
      dat_geo_sf |> cansim_table_filter(!!sym(time_col_nm) == max(!!sym(time_col_nm)))
  }




  empty_geo <- 
    dat_geo_sf |>
    filter(sf::st_is_empty(geometry)) |>
    distinct(dguid, geo) 
  

  if ( nrow ( empty_geo) > 0 ){

    missing_geo_nm  <- empty_geo |> mutate(nm = glue('`{dguid}` `{geo}`')) |> pull() |> paste0(collapse = ' ;')
    glue_warning('Trying to Map without a geometry. at least some dguids you are are trying to plot, do not have a map geometry [{missing_geo_nm}]')
  }
    
  dat_geo_sf <- dat_geo_sf |> filter(! sf::st_is_empty(geometry)) 




  
  filters_str <- attr(dat_geo_sf, 'filters') |> paste0(collapse = ';')
  p <- 
    dat_geo_sf |> 
    ggplot2::ggplot(aes(fill = !!sym(val_col_nm))) +
    geom_sf(color = "black", linewidth = 0.3) +
    geom_sf_label(
        aes(label = glue::glue('{geo}\n({.data[[val_col_nm]]})')), 
        size = 5, 
        fill = "white",          # Background color of the label box
        alpha = 0.2,             # Light transparency (0 = fully transparent, 1 = solid)
        color = "black",       # Border and text color (change as preferred)
        linewidth = 0.4,         # Thickness of the label border box
        label.padding = unit(0.2, "lines") # Controls padding inside the box
      ) +
    labs(
      y = "", 
      x = "",
      title = cansim_table_title(dat_geo_sf),
      subtitle = filters_str,
      caption = glue::glue('cansim :{meta$info$product_id}')
    ) + 
    cansim_default_theme() +
    scale_fill_gradient(
      low = low_val_color, 
      high = high_val_color, 
      labels = scales::comma_format(), # Formatted as in image_0.png
      limits = range(dat_geo_sf[[val_col_nm]]), 
      name = val_col_nm
  ) 
  p
}
