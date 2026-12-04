#### Frequency of occurrence (FO%) ####
# Updated due a newer version of dplyr 2026-12-02 that uses .data pronoun for non-standard evaluation eg. when there no grouping columns, the stomach total is now added directly instead of being joined with "by + charachter (0)", whitch newer dplyr versions rejects.
calc_fo_percent <- function(
    df,
    group_cols = NULL,
    diet_cols = NULL,
    id_col = NULL,
    metadata_cols = NULL,
    strip_prefix = NULL
) {
  if (is.null(group_cols)) {
    group_cols <- character(0)
  }
  
  if (is.null(id_col)) {
    id_col <- attr(df, "id_col")
  }
  
  if (is.null(id_col) || !id_col %in% names(df)) {
    stop("id_col must be supplied or available in attr(df, 'id_col'), and present in df.")
  }
  
  long_df <- pivot_diet_long(
    df = df,
    diet_cols = diet_cols,
    id_col = id_col,
    metadata_cols = metadata_cols,
    prey_col_name = "prey_item",
    value_col_name = "value",
    remove_zero = TRUE,
    remove_na = TRUE,
    strip_prefix = strip_prefix
  )
  
  prey_occ <- long_df |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(group_cols, "prey_item")))) |>
    dplyr::summarise(
      occurrence = dplyr::n_distinct(.data[[id_col]]),
      .groups = "drop"
    )
  
  if (length(group_cols) == 0) {
    result <- prey_occ |>
      dplyr::mutate(n_stomachs = dplyr::n_distinct(df[[id_col]]))
  } else {
    total_stomachs <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) |>
      dplyr::summarise(
        n_stomachs = dplyr::n_distinct(.data[[id_col]]),
        .groups = "drop"
      )
    
    result <- prey_occ |>
      dplyr::left_join(total_stomachs, by = group_cols)
  }
  
  result <- result |>
    dplyr::mutate(
      fo_percent = ifelse(
        n_stomachs > 0,
        100 * occurrence / n_stomachs,
        NA_real_
      )
    )
  
  return(result)
}