##### Calculate IRI = (N% + V%) * FO% ####
calc_iri <- function(
    data_volume,
    data_count,
    group_cols = NULL,
    volume_cols = NULL,
    count_cols = NULL,
    id_col = NULL,
    volume_prefix = NULL,
    count_prefix = NULL
) {
  if (is.null(group_cols)) {
    group_cols <- character(0)
  }
  
  if (is.null(id_col)) {
    id_col <- attr(data_volume, "id_col")
  }
  
  if (is.null(volume_cols)) {
    volume_cols <- attr(data_volume, "diet_cols")
  }
  
  if (is.null(count_cols)) {
    count_cols <- attr(data_count, "diet_cols")
  }
  
  if (is.null(volume_cols) || length(volume_cols) == 0) {
    stop("volume_cols must be supplied or stored in data_volume.")
  }
  
  if (is.null(count_cols) || length(count_cols) == 0) {
    stop("count_cols must be supplied or stored in data_count.")
  }
  
  if (!id_col %in% names(data_volume)) {
    stop("id_col was not found in data_volume.")
  }
  
  if (!id_col %in% names(data_count)) {
    stop("id_col was not found in data_count.")
  }
  
  volume_ids <- sort(unique(data_volume[[id_col]]))
  count_ids <- sort(unique(data_count[[id_col]]))
  
  if (!identical(volume_ids, count_ids)) {
    stop("data_volume and data_count do not contain the same fish IDs.")
  }
  
  v_tbl <- calc_v_percent(
    df = data_volume,
    group_cols = group_cols,
    diet_cols = volume_cols,
    id_col = id_col,
    metadata_cols = attr(data_volume, "metadata_cols"),
    strip_prefix = volume_prefix
  )
  
  fo_tbl <- calc_fo_percent(
    df = data_count,
    group_cols = group_cols,
    diet_cols = count_cols,
    id_col = id_col,
    metadata_cols = attr(data_count, "metadata_cols"),
    strip_prefix = count_prefix
  )
  
  count_long <- pivot_diet_long(
    df = data_count,
    diet_cols = count_cols,
    id_col = id_col,
    metadata_cols = attr(data_count, "metadata_cols"),
    prey_col_name = "prey_item",
    value_col_name = "count_value",
    remove_zero = FALSE,
    remove_na = FALSE,
    strip_prefix = count_prefix
  )
  
  count_long <- count_long |>
    dplyr::mutate(
      count_value = suppressWarnings(as.numeric(count_value)),
      count_value = dplyr::coalesce(count_value, 0)
    )
  
  n_tbl <- count_long |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(group_cols, "prey_item")))) |>
    dplyr::summarise(
      total_n = sum(count_value, na.rm = TRUE),
      .groups = "drop_last"
    ) |>
    dplyr::mutate(
      group_total_n = sum(total_n, na.rm = TRUE),
      n_percent = ifelse(
        group_total_n > 0,
        100 * total_n / group_total_n,
        NA_real_
      )
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(total_n > 0)
  
  join_keys <- c(group_cols, "prey_item")
  
  result <- v_tbl |>
    dplyr::select(dplyr::all_of(join_keys), v_percent) |>
    dplyr::full_join(
      fo_tbl |>
        dplyr::select(dplyr::all_of(join_keys), fo_percent),
      by = join_keys
    ) |>
    dplyr::full_join(
      n_tbl |>
        dplyr::select(dplyr::all_of(join_keys), n_percent),
      by = join_keys
    ) |>
    dplyr::mutate(
      v_percent = dplyr::coalesce(v_percent, 0),
      fo_percent = dplyr::coalesce(fo_percent, 0),
      n_percent = dplyr::coalesce(n_percent, 0),
      iri = (n_percent + v_percent) * fo_percent
    ) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_cols))) |>
    dplyr::mutate(
      iri_percent = ifelse(
        sum(iri, na.rm = TRUE) > 0,
        100 * iri / sum(iri, na.rm = TRUE),
        NA_real_
      )
    ) |>
    dplyr::ungroup()
  
  return(result)
}