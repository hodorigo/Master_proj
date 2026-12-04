##### Calculate item richness ####
calc_item_richness <- function(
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

  if (length(group_cols) > 0) {
    missing_groups <- setdiff(group_cols, names(df))

    if (length(missing_groups) > 0) {
      stop(
        "The following group_cols were not found in df: ",
        paste(missing_groups, collapse = ", ")
      )
    }
  }

  long_df <- pivot_diet_long(
    df = df,
    diet_cols = diet_cols,
    id_col = id_col,
    metadata_cols = metadata_cols,
    prey_col_name = "prey_item",
    value_col_name = "diet_value",
    remove_zero = TRUE,
    remove_na = TRUE,
    strip_prefix = strip_prefix
  )

  result <- long_df |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_cols))
    ) |>
    dplyr::summarise(
      item_richness = dplyr::n_distinct(prey_item),
      .groups = "drop"
    )

  return(result)
}
