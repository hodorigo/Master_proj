#### Standardize and validate user-defined columns ####
prepare_diet_data <- function(df,
                              metadata_cols,
                              diet_cols,
                              ignore_cols = NULL,
                              id_col = NULL,
                              clean_names = TRUE) {
  df <- as.data.frame(df)
  ignore_cols <- ignore_cols %||% character(0)
  
  if (clean_names) {
    names(df) <- .clean_names_vec(names(df))
    metadata_cols <- .clean_names_vec(metadata_cols)
    diet_cols <- .clean_names_vec(diet_cols)
    ignore_cols <- .clean_names_vec(ignore_cols)
    if (!is.null(id_col)) {
      id_col <- .clean_names_vec(id_col)
    }
  }
  
  report_missing <- function(requested, label) {
    missing <- setdiff(requested, names(df))
    if (length(missing) > 0) {
      warning(
        "The following ", label, " were not found and will be ignored: ",
        paste(missing, collapse = ", ")
      )
    }
  }
  
  report_missing(metadata_cols, "metadata_cols")
  report_missing(diet_cols, "diet_cols")
  report_missing(ignore_cols, "ignore_cols")
  
  metadata_cols <- intersect(metadata_cols, names(df))
  diet_cols <- intersect(diet_cols, names(df))
  ignore_cols <- intersect(ignore_cols, names(df))
  
  if (length(diet_cols) == 0) {
    stop("No diet columns were found in the dataset.")
  }
  
  if (length(metadata_cols) == 0) {
    warning("No metadata columns were supplied or found.")
  }
  
  selected_cols <- unique(c(metadata_cols, diet_cols, ignore_cols))
  out <- df[, selected_cols, drop = FALSE]
  
  if (!is.null(id_col)) {
    if (!id_col %in% names(out)) {
      stop("id_col was not found in the data.")
    }
  } else {
    out$.stomach_id <- seq_len(nrow(out))
    id_col <- ".stomach_id"
  }
  
  diet_df <- out |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(diet_cols),
        ~ suppressWarnings(as.numeric(.x))
      )
    )
  
  attr(diet_df, "metadata_cols") <- metadata_cols
  attr(diet_df, "diet_cols") <- diet_cols
  attr(diet_df, "ignore_cols") <- ignore_cols
  attr(diet_df, "id_col") <- id_col
  
  return(diet_df)
}