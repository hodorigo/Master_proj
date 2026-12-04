#### Levin's niche breadth index (B) and standardized Levin's index (BA) ####
calc_levins_breadth <- function(
    df,
    group_cols = NULL,
    diet_cols = NULL,
    id_col = NULL,
    metadata_cols = NULL,
    strip_prefix = NULL,
    standardize_by = c("area", "group", "global"),
    area_col = "sampling_area"
) {
  standardize_by <- match.arg(standardize_by)
  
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
  
  if (length(group_cols) == 0) {
    stop("At least one grouping column is required.")
  }
  
  if (standardize_by == "area" && !area_col %in% group_cols) {
    stop(
      "standardize_by = 'area' requires area_col ('", area_col,
      "') to be included in group_cols."
    )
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
  
  diet_summary <- long_df |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(c(group_cols, "prey_item")))
    ) |>
    dplyr::summarise(
      total_diet_value = sum(diet_value, na.rm = TRUE),
      .groups = "drop"
    )
  
  result <- diet_summary |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) |>
    dplyr::mutate(
      group_total_value = sum(total_diet_value, na.rm = TRUE),
      p_i = total_diet_value / group_total_value
    ) |>
    dplyr::summarise(
      levins_b = 1 / sum(p_i^2, na.rm = TRUE),
      n_prey_used = dplyr::n(),
      .groups = "drop"
    )
  
  if (standardize_by == "group") {
    result <- result |>
      dplyr::mutate(n_available = n_prey_used)
  } else if (standardize_by == "area") {
    available_prey <- diet_summary |>
      dplyr::select(dplyr::all_of(c(area_col, "prey_item"))) |>
      dplyr::distinct() |>
      dplyr::group_by(dplyr::across(dplyr::all_of(area_col))) |>
      dplyr::summarise(n_available = dplyr::n(), .groups = "drop")
    
    result <- result |>
      dplyr::left_join(available_prey, by = area_col)
  } else if (standardize_by == "global") {
    total_prey <- diet_summary |>
      dplyr::distinct(prey_item) |>
      nrow()
    
    result <- result |>
      dplyr::mutate(n_available = total_prey)
  }
  
  result <- result |>
    dplyr::mutate(
      levins_ba = dplyr::if_else(
        n_available > 1,
        (levins_b - 1) / (n_available - 1),
        0
      )
    )
  
  return(result)
}