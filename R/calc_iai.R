##### IAi = (FO% * V%) / sum(FO% * V%) * 100 ####
calc_iai <- function(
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
  
  v_tbl <- calc_v_percent(
    df = df,
    group_cols = group_cols,
    diet_cols = diet_cols,
    id_col = id_col,
    metadata_cols = metadata_cols,
    strip_prefix = strip_prefix
  )
  
  fo_tbl <- calc_fo_percent(
    df = df,
    group_cols = group_cols,
    diet_cols = diet_cols,
    id_col = id_col,
    metadata_cols = metadata_cols,
    strip_prefix = strip_prefix
  )
  
  result <- v_tbl |>
    dplyr::select(
      dplyr::all_of(group_cols),
      prey_item,
      v_percent
    ) |>
    dplyr::left_join(
      fo_tbl |>
        dplyr::select(
          dplyr::all_of(group_cols),
          prey_item,
          fo_percent
        ),
      by = c(group_cols, "prey_item")
    ) |>
    dplyr::mutate(
      fo_v_product = fo_percent * v_percent
    ) |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(group_cols))
    ) |>
    dplyr::mutate(
      sum_fo_v = sum(fo_v_product, na.rm = TRUE),
      iai = ifelse(
        sum_fo_v > 0,
        100 * fo_v_product / sum_fo_v,
        NA_real_
      )
    ) |>
    dplyr::ungroup()
  
  return(result)
}