
new_line <- function(){cat('\n')}

#' Print method for cansim_tibble objects
#'
#' @description
#' Custom print method for objects of class `cansim_tibble` that displays
#' CANSIM-specific metadata before printing the underlying tibble.
#'
#' @param x An object of class `cansim_tibble`.
#' @param ... Additional arguments passed to the underlying print method.
#'
#' @method print cansim_tibble
#' @export
print.cansim_tibble <- function(x, n = 10, ...) {

  md <- attr(x, "metadata")
  lang <- attr(x, "language")
  is_fr <- is_french(lang)
  # Header
  glue_cat("--- CANSIM Info ---")
  glue_cat("language: {lang}")
  new_line()

  # Metadata
  if (is_fr) {

    glue_cat(
      "({md$info$numero_didentification_du_produit}) -- {md$info$titre_du_cube}"
    )
    new_line()
    glue_cat("url       : {md$info$url}")
    new_line()
    glue_cat("frequence : {md$info$frequence}")
    new_line()
    glue_cat(
      "periode   : {md$info$debut_de_la_periode_de_reference} - ",
      "{md$info$fin_de_la_periode_de_reference}"
    )

  } else {
    new_line()
    glue_cat(
      "({md$info$product_id}) -- {md$info$cube_title}"
    )
    new_line()
    glue_cat("url       : {md$info$url}")
    new_line()
    glue_cat("frequency : {md$info$frequency}")
    new_line()
    glue_cat(
      "period    : {md$info$start_reference_period} - ",
      "{md$info$end_reference_period}"
    )
  }

  # Dimensions
  dim_nm <- if (is_fr) {
    "nom_de_la_dimension"
  } else {
    "dimension_name"
  }

  new_line()
  glue_cat(
    "dims      : ",
    "{paste0(md$dimensions[[dim_nm]], collapse = ', ')}\n"
  )

  # DGUID summary
  dguid_summary <- attr(x, "dguid_summary")

  if ( ! is.null(dguid_summary)) {

    new_line()
    glue_cat("-- dguid summary --")
    new_line()
    glue_cat(
      "doc       : ",
      "https://www150.statcan.gc.ca/n1/pub/92f0138m/",
      "92f0138m2019001-eng.htm"
    )
    new_line()
    new_line()
    print(tibble::as_tibble(dguid_summary))
  }

  # Dimensions 
  glue_cat("-- Dimension Summary --")
  new_line()  
  console_wid <- cli::console_width()
  dims <- md$dimensions
  mems <- md$members
  dim_id <- cansim_default_dimension_id_col(language = lang)
  dim_nm <- cansim_default_dimension_name_col(language = lang)
  mem_nm <- cansim_default_member_name_col(language = lang)





  console_width <- cli::console_width()

  dim_names <- dims[[dim_nm]]

  # Maximum width of the dimension-name column
  dim_width <- min(
    max(nchar(dim_names, type = "width"), na.rm = TRUE),
    30L
  )

  # Leave room for " : " and one safety column
  member_width <- max(
    1L,
    console_width - dim_width - 4L
  )

  walk2(dims[[dim_id]], dims[[dim_nm]], \(.idim, .dim_nm) {

    # ---- Dimension name ----

    dim_was_truncated <-
      cli::ansi_nchar(.dim_nm, type = "width") > dim_width

    dim_display <- cli::ansi_strtrim(
      .dim_nm,
      width = dim_width,
      ellipsis = "..."
    )

    # Pad with spaces, NOT a tab
    dim_display <- stringr::str_pad(
      dim_display,
      width = dim_width,
      side = "right"
    )

    # ---- Members ----

    mem_str <-
      mems[mems[[dim_id]] == .idim, mem_nm][[mem_nm]] |>
      as.character() |>
      paste(collapse = "; ")

    # ---- Complete line ----

    line <- paste0(
      dim_display,
      " : ",
      mem_str
    )

    # Final safety truncation.
    # -1 prevents terminal wrapping when the string is exactly console_width.
    line <- cli::ansi_strtrim(
      line,
      width = max(1L, console_width - 1L),
      ellipsis = "..."
    )

    cat(line)
    new_line()

    # Full dimension name underneath if it was truncated
    if (dim_was_truncated) {
      cat("  ", .dim_nm, sep = "")
      new_line()
    }
  })





  glue_cat("-- End Dimension Summary --")



  # Filters
  filters <- attr(x, "filters")

  if (!is.null(filters)) {

    new_line()
    glue_cat("-- filters --")
    new_line()

    purrr::walk(
      filters,
      ~ {
        glue_cat("{.x}")
        new_line()
    })

    glue_cat("-- end filters --")
    new_line()
  }

  # Data
  new_line()
  glue_cat("-- Data --")
  new_line()
  n_print <- min(nrow(x), n)
  x |> tibble::as_tibble() |> sample_n(n_print) |> print()
  new_line()


  glue_cat("--- CANSIM Info ---")
}





#' Summary method for cansim_tibble objects
#'
#' @description
#' Provides a summary of the CANSIM metadata associated with a `cansim_tibble` object.
#'
#' @param object An object of class `cansim_tibble`.
#' @param ... Additional arguments passed to the underlying summary method.
#' 
#' @method summary cansim_tibble
#' @export
summary.cansim_tibble <- function(object, ...) {
  md <- attr(object, "metadata")
  lang <- attr(object, "language")
  is_fr <- is_french(lang)
  
  glue_cat("--- CANSIM Info ---language: {lang}")
  new_line()
  if (is_fr) {
    glue_cat("({md$info$numero_didentification_du_produit}) -- {md$info$titre_du_cube}")
    new_line()
    glue_cat("url : {md$info$url}")
    new_line()
    glue_cat("frequence : {md$info$frequence}")
    new_line()
    glue_cat("periode : {md$info$debut_de_la_periode_de_reference} - {md$info$fin_de_la_periode_de_reference}")
    new_line()

  } else {
    glue_cat("({md$info$product_id}) {md$info$cube_title}")
    new_line()
    glue_cat("url : {md$info$url}")
    new_line()
    glue_cat("frequency : {md$info$frequency}")
    new_line()
    glue_cat("period : {md$info$start_reference_period} - {md$info$end_reference_period}")
    new_line()
  }
  
  NextMethod()
}
