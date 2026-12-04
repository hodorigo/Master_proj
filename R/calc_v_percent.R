#### Percentage of volume (V%) ####
calc_v_percent <- function(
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
  
  result <- long_df |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(group_cols, "prey_item")))) |>
    dplyr::summarise(
      total_volume = sum(value, na.rm = TRUE),
      .groups = "drop_last"
    ) |>
    dplyr::mutate(
      group_total_volume = sum(total_volume, na.rm = TRUE),
      v_percent = ifelse(
        group_total_volume > 0,
        100 * total_volume / group_total_volume,
        NA_real_
      )
    ) |>
    dplyr::ungroup()
  
  return(result)
}