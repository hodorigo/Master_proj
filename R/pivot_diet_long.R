#### Convert wide prey columns to long format ####
pivot_diet_long <- function(
    df,
    diet_cols = NULL,
    id_col = NULL,
    metadata_cols = NULL,
    prey_col_name = "prey_item",
    value_col_name = "value",
    remove_zero = TRUE,
    remove_na = TRUE,
    strip_prefix = NULL
) {
  df <- as.data.frame(df)
  
  if (is.null(diet_cols)) {
    diet_cols <- attr(df, "diet_cols")
  }
  
  if (is.null(id_col)) {
    id_col <- attr(df, "id_col")
  }
  
  if (is.null(metadata_cols)) {
    metadata_cols <- attr(df, "metadata_cols")
  }
  
  if (is.null(diet_cols) || length(diet_cols) == 0) {
    stop("diet_cols must be supplied or available in attr(df, 'diet_cols').")
  }
  
  if (is.null(id_col) || length(id_col) != 1) {
    stop("id_col must be supplied or available in attr(df, 'id_col').")
  }
  
  if (!id_col %in% names(df)) {
    stop("id_col was not found in df.")
  }
  
  missing_diet <- setdiff(diet_cols, names(df))
  if (length(missing_diet) > 0) {
    stop(
      "The following diet_cols were not found in df: ",
      paste(missing_diet, collapse = ", ")
    )
  }
  
  if (is.null(metadata_cols)) {
    metadata_cols <- character(0)
  }
  
  missing_meta <- setdiff(metadata_cols, names(df))
  if (length(missing_meta) > 0) {
    warning(
      "The following metadata_cols were not found in df and will be ignored: ",
      paste(missing_meta, collapse = ", ")
    )
    metadata_cols <- intersect(metadata_cols, names(df))
  }
  
  keep_cols <- unique(c(id_col, metadata_cols, diet_cols))
  
  long_df <- df |>
    dplyr::select(dplyr::all_of(keep_cols)) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(diet_cols),
      names_to = prey_col_name,
      values_to = value_col_name,
      values_drop_na = FALSE
    )
  
  if (!is.null(strip_prefix)) {
    long_df[[prey_col_name]] <- ifelse(
      startsWith(long_df[[prey_col_name]], strip_prefix),
      substring(long_df[[prey_col_name]], nchar(strip_prefix) + 1),
      long_df[[prey_col_name]]
    )
  }
  
  if (remove_na) {
    long_df <- long_df |>
      dplyr::filter(!is.na(.data[[value_col_name]]))
  }
  
  if (remove_zero) {
    long_df <- long_df |>
      dplyr::filter(.data[[value_col_name]] > 0)
  }
  
  long_df <- tibble::as_tibble(long_df)
  
  return(long_df)
}