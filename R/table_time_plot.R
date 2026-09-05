


require(ggplot2)
# cansimTableNumber <- '14-10-0287'
# dat <- cansim_get(cansimTableNumber) 

# class(dat)

# dat_f <- 
#   dat |>
#   cansim_table_filter(
#     labour_force_characteristics == 'Employment', 
#      data_type == 'Unadjusted',
#      age_group == '15 to 24 years' ,
#      gender %in% c('Women+', 'Men+'),
#      statistics == c('Estimate'),
#     boundary_type = 'pr_'
#   )
# cansim_time_plot(dat_f, scales = 'free_y')
# cansim_time_plot(dat_f, facet_col_nm = 'gender', color_col_nm = 'geo' , scales = 'free_y')


# dat_f <- 
#   dat |> cansim_table_filter(
#       labour_force_characteristics == 'Employment', 
#       data_type == 'Unadjusted',
#       age_group == '15 to 24 years' ,
#       gender == 'Total - Gender',
#       statistics == c('Estimate'),
#       geo == 'Alberta',
#       boundary_type = 'pr_'
#   )
# cansim_time_plot(dat_f, scales = 'free_y')





cansim_table_number <- function(dat){
  curr_lang <- attr(dat, 'language')
  nm <- cansim_default_product_id_nm(curr_lang)

  md = attr(dat, 'metadata')
  md$info[[nm]]
}
cansim_table_title <- function(dat){
  curr_lang <- attr(dat, 'language')
  nm <- cansim_default_title_nm(curr_lang)

  md = attr(dat, 'metadata')
  md$info[[nm]]
}


cansim_frequecy <- function(dat){
  curr_lang <- attr(dat, 'language')
  nm <- cansim_default_frequency(curr_lang)
  md = attr(dat, 'metadata')
  md$info[[nm]]
}


cansim_date_parse <- function(x){
# 1. Standardize Quarters (e.g., 2024-Q1 -> 2024-01-01)
    y = str_replace(x, "(?i)(\\d{4})-Q(\\d)", "\\1-0\\2-01")
    
    # 2. Parse mixed formats
    # y = year, m = month, d = day
    lubridate::parse_date_time(y, orders = c("ymd", "ym", "y"))
}





cansim_default_theme <- function(){
  theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 14),
      
      # 1. Larger Caption
      plot.caption = element_text(size = 12), 
      
      # 2. Larger Legend Text (Title and Keys)
      legend.title = element_text(size = 14),
      legend.text = element_text(size = 12),
      
      # 3. Larger X and Y Axis Labels and Titles
      axis.title = element_text(size = 14), # For "X Title" and "Y Title"
      axis.text = element_text(size = 12),  # For the actual numbers/labels on the axes
      
      # 4. Larger Facet Labels (Strips)
      strip.text = element_text(size = 14, face = "bold"), 
      
      plot.margin = margin(t = 20, r = 10, b = 10, l = 10), 
      panel.border = element_rect(color = "grey80", fill = NA, linewidth = 1), # Updated size to linewidth
      panel.spacing = unit(0.5, "lines")
    )
}


# dat <- cansim_get('18-10-0251')
# dat_root <- dat |> cansim_table_filter_root_vectors()
# dat_root |> cansim_time_plot()



# dat <- cansim_get('18-10-0265')
# dat_root <- dat |> cansim_table_filter_root_vectors()
# dat_root |> cansim_time_plot()

# dat <- cansim_get('18-10-0272')
# dat |> cansim_time_plot()
# dat_root <- dat |> cansim_table_filter_root_vectors()
# dat <- dat_root |> cansim_table_filter(north_american_product_classification_system_napcs == 'Diesel fuel [261221]') |>
#   cansim_plot_map(dat)


# dat <- cansim_get('32-10-0056')|> cansim_table_filter_root_vectors()
# dat |> cansim_time_plot()

# coord <- dat |> cansim_table_filter(commodities == 'Equity') |> pull(coordinate) |> unique()
# dat |> cansim_get_fulltable() |> cansim_table_children(coord = coord, i_dim = 1) |>  
#   cansim_plot_map()

# # dat_f |> distinct(facteur_scalaire, identificateur_scalaire, unite_de_mesure, identificateur_dunite_de_mesure)
# # dat_e |> distinct(scalar_factor , scalar_id , uom, uom_id)
# #dat <- dat_e


cansim_time_plot <- function(
    dat, 
    meta = attr(dat, 'metadata'), 
    curr_lang = attr(dat, 'language'),
    #boundary_type = 'pr_', 
    val_col_nm = cansim_default_value(curr_lang),
    time_col_nm = cansim_default_ref_date(curr_lang),
    scale_col_nm = cansim_default_scale_factor_nm(curr_lang),
    uom_col_nm = cansim_default_uom_nm(curr_lang),
    facet_col_nm = NULL, 
    color_col_nm = NULL, 
    scales = 'free_y',
    max_num_total_lines = 50,
    max_num_lines_per_facet = 20,
    max_num_total_points = 50000,
    max_num_total_facets = 25,
    ...
){
  

# dat_f <- cansim_get(cansimTableNumber, language = 'fr') |> cansim_table_filter_root_vectors()
# dat_e <- cansim_get(cansimTableNumber, language = 'en') |> cansim_table_filter_root_vectors()



  # Capture user-supplied overrides before any auto-detection
  user_facet  <- facet_col_nm
  user_color  <- color_col_nm
  

  dim_nm <- cansim_default_dim_name_col(curr_lang)
  dim_id <- cansim_default_dim_id_col(curr_lang)
  cansimTableNumber =  cansim_table_number(dat)


  dim_summary <- 
    meta$dimensions |> purrr::pmap_dfr(\(...){
      curr_row <- list(...)
      
      dim_col_nm <- 
        if (curr_row[[dim_nm]] == cansim_default_geo_dim_name(curr_lang)){
          'geo'
        }
        else {
          make_clean_names(curr_row[[dim_nm]])
        }
      if ( ! dim_col_nm %in% colnames(dat)) {
        glue_warning('Unable to find column `{dim_nm}`, assciated with dimension, `{curr_row[[dim_nm]]}` in table : `{cansimTableNumber}`')
      }
      dim_col_nm
      dat |> 
        count(!!sym(dim_col_nm)) |>
        as_tibble() |>
        set_names(c('values', 'record_counts')) |>
        mutate(dim_col_nm = dim_col_nm, dim_nm = curr_row[[dim_nm]]) |>
        mutate(member_counts = nrow(cur_data()))
    })

  dat[['scale_uom']] <- paste(dat[[scale_col_nm]], dat[[uom_col_nm]])
  

  dim_summary <- 
    dat |> 
      count(scale_uom, name = 'record_counts') %>%
      mutate(., member_counts = nrow(.)) |>
      rename(values := scale_uom) |>
      mutate(dim_col_nm = 'scale_uom', dim_nm = 'Units') |>
      as_tibble() |>
      bind_rows(
        dim_summary
      )

  num_multi_val_dim <- dim_summary |> filter(member_counts > 1) |> distinct(dim_col_nm ) |> nrow()

  multi_member_dims_all <- dim_summary |> filter(member_counts > 1) |> distinct(dim_col_nm, member_counts ) |> arrange(desc(member_counts)) 
  multi_member_dims <- multi_member_dims_all
  if ( ! is.null(user_color)){
    multi_member_dims <- 
      multi_member_dims |> filter( dim_col_nm != user_color)
  }
  if ( ! is.null(user_facet)){
    multi_member_dims <- 
      multi_member_dims |> filter( dim_col_nm != user_facet)
  }  
  if (is.null(user_facet) & is.null(color_col_nm)) {
    if (num_multi_val_dim >= 3) {
      facet_col_nm <- multi_member_dims |> head(2) |> pull(dim_col_nm)
      color_col_nm <- multi_member_dims |> slice(3) |> pull(dim_col_nm)
    } else if (num_multi_val_dim == 2) {
      facet_col_nm <- multi_member_dims |> head(1) |> pull(dim_col_nm)
      color_col_nm <- multi_member_dims |> tail(1) |> pull(dim_col_nm)
    } else if (num_multi_val_dim == 1) {
      facet_col_nm <- NULL
      color_col_nm <- multi_member_dims |> tail(1) |> pull(dim_col_nm)
    }
  }else if (is.null(user_facet)){
    facet_col_nm <- multi_member_dims |> head(2) |> pull(dim_col_nm)
  }else if (is.null(user_color)){
    color_col_nm <- multi_member_dims |> head(2) |> pull(dim_col_nm)
  }





  num_total_lines <- 
    multi_member_dims_all |>
    filter(dim_col_nm %in% c(facet_col_nm, color_col_nm)) |>
    pull(member_counts) |>
    prod()
  if (num_total_lines > max_num_total_lines){
    glue_stop('Trying to plot table `{cansimTableNumber}` There are `{num_total_lines}` total lines. Try to filter this down to {max_num_total_lines} or less.')
  }




  if (nrow(dat) > max_num_total_points){
    glue_stop('Trying to plot table `{cansimTableNumber}` There are `{nrow(dat)}` total points. Try to filter this down to `{max_num_total_points}` or less.')
  }

  dims_being_used <- unique(c(facet_col_nm, color_col_nm))

  dat_not_unique <- 
    dat |>
      summarise(n = n(),.by = c(dims_being_used, time_col_nm)) |>
      #head(3)
      filter(n > 1)

  if (nrow(dat_not_unique) > 0){
        dup_head <- paste(capture.output(head(dat_not_unique, 3)), collapse = "\n")
        glue_stop('Trying to plot table `{cansimTableNumber}` There are `{nrow(dat_not_unique)}` Not unique points. Try to filter this down.\n sample of duplicate entries:\n {dup_head}')
  }

  num_total_facets <- 
    multi_member_dims_all |>
    filter(dim_col_nm %in% c(facet_col_nm)) |>
    pull(member_counts) |>
    prod()
  if (num_total_facets > max_num_total_facets){
    facet_dims_str <-     
      multi_member_dims_all |>
      filter(dim_col_nm %in% c(facet_col_nm)) |> 
      pull(dim_col_nm) |> 
      paste0(collapse =', ' )
    glue_stop('Trying to plot table `{cansimTableNumber}` There are `{num_total_facets}` facets. for dims [{facet_dims_str}]. Flter this to `{max_num_total_facets}` or less.')
  }


  lines_per_facet <- num_total_lines / num_total_facets
  if (lines_per_facet > max_num_lines_per_facet){
    glue_stop('Trying to plot table `{cansimTableNumber}` There are `{lines_per_facet}` lines. for `{num_total_facets}` facets. Flter this to `{max_num_lines_per_facet}` or less.')
  }

  
  
  # Make sure it is date formated  
  dat[[time_col_nm]] <- 
    cansim_date_parse(dat[[time_col_nm]])


  # Determine the base aesthetics
  aes_args <- list(x = sym(time_col_nm), y = sym(val_col_nm))

  # Add color to the list if it is not null
  if (!is.null(color_col_nm)) {
    aes_args$color <- sym(color_col_nm)
  }



  p <- dat |>
    ggplot2::ggplot(aes(x = !!sym(time_col_nm), y = !!sym(val_col_nm))) 


  
  if (!is.null(color_col_nm)) {
    p <- p + aes(color = !!sym(color_col_nm))
  }

  # Conditionally add faceting
  if (length(facet_col_nm) == 1) {
    # Wrap by one variable
    p <- p + facet_wrap(as.formula(paste("~", facet_col_nm)), scales = scales)
  } else if (length(facet_col_nm) == 2) {
    # Grid by two variables (rows ~ columns)
    p <- p + facet_grid(as.formula(paste(facet_col_nm[1], "~", facet_col_nm[2])), scales = scales)
  }


  filters_str <- attr(dat, 'filters') |> paste0(collapse = ';')


  # Update p by assigning the result of the additions back to it
  p <- p + geom_line() +
    labs(
      y = "", 
      x = "",
      title = cansim_table_title(dat),
      subtitle = filters_str,
      caption = glue::glue('cansim :{meta$info$product_id}')
    ) +
    cansim_default_theme()

  # Now return the fully constructed plot
  return(p)
}

