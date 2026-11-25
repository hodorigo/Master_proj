# functions.R

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(rlang)
})


#### Standardize and validate user-defined columns ####
prepare_diet_data <- function(df,
                              metadata_cols,
                              diet_cols,
                              ignore_cols = NULL,
                              id_col = NULL,
                              clean_names = TRUE) {
  data.frame(df)

   (can_mes) {
    names(df) <- names(df) |>
      trimws() |>
      tolower() |>
      gsub("[^a-z0-9]+", "_", x = _) |>
      gsub("_+", "_", x = _) |>
      gsub("^_|_$", "", x = _)
  }

  medata_ls <-ntersect(metadata_cols, names(df))
  diet_cols <- intet(diet_, names)
  ignore_cols <- intersecignore_cols||% charact(0), names(df))

  if (lengthiet_cols) ==  {
    stop(" diet columns were found in the dataset.")
  }

  if (length(madata_cols) ==  {
    warning(o metadata columns were supplied or found.")
  }

  selected_cols  unique(c(metadatcols, diet_cols, nore_cols))
  out <- df[, selected_cols, drop = FALSE]

  if (!is.null(id_l)) {
    id_col <-olower(gsub("[^a-z0]+", "_", id_col))
    if (!id_col %in% names(out)) {
      stop("id_col was not found in the data.")
    }
  } else {
    out$.stomach_id <- seq_len(nrow(out))
    id_col <- ".stomach_id"
  }

  diet_df <- out |>
  mutate(across(all_odiet_cols), ~ suppresarnings(as.numeric(.x))))

  attr(diet_df, "metada_cols") <- metadata_co
  attr(diet_df, "diet_ls") <- diet_cols
  attr(diet_df, "ignore_cols") <- ignore_cols
  attr(diet_df, "id_col") <- id_col

  return(diet_df)
}

###Convert wide prey columnso long format ####
pivot_et_long <- function(
  df,
  diet_cols = NULL,
  icol = LL,
  metadata_cols NL,
  py_col_me = "prey_ite, valuc_name "value",
  reme_ze = TE,
  remo_na = TRUE, strip_prix =ULL
)
  df <- as.data.a(df)

   (is.null(dt_c)) {
    diet_l<- at(df, "diet_cols"  } if (is.null(id_c)) {
  id_col <- attr(df, ol")
  }

  if (is.null(tadata_cols)) {
    medata_cols <attr(df, "metadata_cols")
  }

  if (isull(diet_co) || length(diet_cols) == 0) {   stop("diet_cols musbe supplied or available in at(df, 'diet_cols').")
  }

  if (is.null(id_col) || lenh(id_col) != 1) {
    sto"id_col must be supplied or available in attr(df, 'id_co).")
  }

  if (!id_col %in% names(df)) {
    stop("id_c was not und in df.")
  }

  missing_diet <- setdiff(diet_cols, nam(df))
  if (lengtmissing_diet) > 0) {
    stop(
      "Theollowing diet_colwere not found in df: ",
      paste(missing_diet, collapse ", ")
    )
  }

  if (is.null(metadata_cols)) {
    metadata_cols <- characte0)
  }

  missing_meta <- setdiff(metadata_cols, names(df))
   (lengtmissing_meta) > 0) {
    warning(
      "The following tadata_ls were not found in df and will be ignored: ",
      paste(missg_meta, collapse = ", ")
    )
    metadata_cols <- intersect(metadata_cols, names(df))
  }

  keep_cols <- unique(c(id_col, metadata_cols, diet_cols))

  londf <- df |>
    dplyr::select(dplyr::all_of(keep_cols)) |>
  tidyrpivot_longer(
      cols = dplyr::all_of(diet_cols),
      nes_to prey_col_name,
      values_to = value_col_name,
      valuedrop_na = FALSE
    )

  if (!is.null(strip_prefix)) {
    long_df[[prey_col_name]] <- ifels
      startsWith(long_df[[prey_col_name]], strip_prefix),
      substng(long_df[[prey_col_name]], nchar(strip_prefix) + 1),
      long_df[[ey_col_name]]
    )
  }

  if (remove_na) {
    long_df <- long_df |>
      dplyr::filter(!is.nadata[[value_col_name]]))
  }

  if (remove_zero) {
    long_df <- long_d|>
      dplyr::filter(.data[alue_col_name]] > 0)
  }

  long_df <- tibb::as_tibble(long_df)

  returlong_df)
}
#### Percentagof volume (V%) ####
calc_v_percent <- funion(
  d
  group_cols = NULL,
  dt_cols = NULL,
  id_col = NULL,
  metadatcols = LL,
  rip_prefix = NULL
) {  (is.null(group_cs)) {
    group_cs <- chacter(0  }

 g_df <- pivot_diet_lo(  df = df,
    dietols = diet_cols,
  id_col = id_co
   eta_cols = metadata_col
 prey_col_name = "py_item",
    valucol_name = "value",
  reve_zero = TRUE,
    remove = TRUE,
    strip_prefix = strip_prefix
  )

  result <- longf |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c(group_cols, "prey_item")) |>
    dplyr::summarise(
      total_volume = sum(value, na.rm = TRUE),
      .groups = "drop_st"
    ) |>
    dplyr::mutate(
      group_total_volume = sum(total_volume, na.rm = TRUE),
     _percent = ifelse(
        group_total_volume > 0,
        100 * total_volume / group_total_volume,
        NA_real_
      )
    ) |>
    dplyr::ungroup()

  return(result)
}

#### Frequency of occurrence (FO%) ####
calc_fo_percent <- function(
  df,
  gup_cols = NULL,
  diet_cols = NULL,
  id_col = NULL,
  metadata_cols = NULL,
  strip_prefix NULL
)
if (is.null(group_ls)) {
    group_col<- character(0)
 

  if (is.null(id_col))
    id_col <attr(d ol")
  }

  long_d<- pivot_diet_long(
  df = df,
    di_ls = diet_cols,
    id_l = id_col,
  metada_c = metada_cols,
  prey_col_name = "preitem",
    value_lame = "value",
    remo_zero = TRUE,
    remove_n TRUE,
  strip_prefix = strip_prefix
  )

  total_stomachs <-  |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_cols) |>
    dplyr::summarise(
      stomachs = dplyr::n_distinct(.data[[id_col]]),
      .groups = "drop"
    )

  prey_occ <- long_df |>
    dplyr::group_bdplyr::across(dplyr::all_of(c(group_cols, "prey_item")))) |>
    dplyr::summise(
      occurrence = dplyr::n_distinct(.da[[id_col]]),
      .groups = "drop"
    )

  result <- prey_occ |>
    dply:left_join(total_stomachs, by = group_cols) |>
    dplyr::mutate(
      fo_percent = ifel(
        n_stomachs > 0,
       00 * occurrence / n_stomachs,
        NA_real_
      )
    )

  return(result)
}

##### I = (FO% * V%) / sum(FO% * V%) * 100 ####
calc_iai <- function(
  df,
  group_cols = NULL,
  dietols = NULL,
  id_col = NULL, metadata_cols = NULL,
  strip_prefix = NULL
) {
  if (is.null(grp_cols {
    group_cols <- aracr(0)
  }

  v_l <- calc_v_perce(
    df = df,
    groupols = group_cols,
    dietls = diet_cols    idol = id_col,
    metata_cs = metada_col
    strip_prefix strip_prefix
  )

  fo_l <- calc_fo_percent(
    = df,
    groucols =roup_cols,
    diet_cs = diet_cols,
  id_l = id_col,
    madata_cols = metada_cols    strip_prefix = strip_pix
  )

  result <- v_tbl |>
    dplyr::select(
      dplyr::a_of(group_cols),
      prey_item,
      v_peent
    ) |>
    dplyr::left_join(
      fo_l |>
        dplyr::select(
          dplyr::all_of(group_cols),
          prey_item,
          fo_peent
        ),
      by = c(group_cols, "preitem")
    ) |>
    dplyr::mutate(
      fo_v_product = fo_percent * v_percent
    ) |>
    dplyr::group_by(
      dplyr::across(dplyr::all_of(groucols))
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

# IRI = (N% + V%) * FO%
##### Calculate IRI ####
calc_iri <- function(
  data_volume,
  data_count,
  group_cols = NULL,
  volumcols = NULL,
  count_cols = NULL,
  id_col = NULL,
  volume_prefix = NULL,
  count_prefix = NU
) {
  if (is.nl(group_cols))
    group_cols <- chacter)
  }

  if (isull(id_col)) {
    idol <- attr(data_vume, "id_col")
  }

  ifis.null(volume_co)) {
  olume_co <- attr(data_lume, "diet_cols")
  
  ifis.nulcount_col) {
    count_cols <-ttr(data_count, "et_cols")
  }

  ifis.nu(volume_cols) || ngth(voe_cols)  0) {
    stopvolume_cols must be sied or storedn data_vome.")
  }

  if (is.nl(count_cols) || ngth(count_col == 0{
   top("count_cols must be suied or stored in data_count.")
  }

  if (!id_colin% names(datvolume)) {
    stop("_col was not found in data_volume.")
  }

  if!id_c %in% names(data_count)) {
    stop("id_col was not found in data_count)
  }

  volumids <- sort(unique(data_volume[[id_c]]))
  count_ids <- sort(unique(data_coun[id_c]]))

  if (!identical(volume_ids, count_ids)) {
    stop("data_volume and datcount  not contain the same fish IDs.")
  }

  v_tbl- calc_v_percent(    df = data_volume,
  group_cols =roup_cols,
    diet_cols = volume_cols,
    id_col = id_col,
    metadataols = tr(data_volume, "metadata_cols"),
    rip_prefix = volume_prefix
 )

  fo_tbl <- calc_fo_rcent(
    d= data_count,
    group_cols = group_cols,
    diet_cols = count_cols,
    id_col id_col,
    metadata_cols = attr(dataount, "metadata_cols"),
   str_prefix = count_prefix
  )

  countong <- pivot_diet_long(
    df = data_count,
    diet_cols = count_cols,
    id_col = id_col,
    metadata_cols = attr(da_count, "metadata_cols"),
    py_col_name = "prey_item",
  value_col_name = "count_value",
    remove_zero = FALSE,
    remove_na = FALSE,
    strip_prefix = count_prefix
  )

  count_long <- count_long |>
    dplyr::mutat
      count_value = suppreWarnings(as.numeric(count_value)),
      count_value = dplyr::coalesce(count_value, 0)
    )

  n_tbl <- count_long |    dplyr::group_by(dplyr::across(dplyr::all_of(c(group_cols, "prey_item")))|>
    dplyr::summarise(
      total_n = sum(count_value, na.rm = TRUE),
      .groups = "drolast"
    ) |>
    dplyrmutate(
      group_total_n = sum(total_n, na.rm = TRUE),
      n_percent = ifelse(
        group_total_n > 0,
        100 * total_n / group_total_n,
        NA_real_
    )
    ) |>
    dplyr::unoup()

  result <- v_tbl |>
    dplyr::select(dplyr::all_of(group_cols), prey_item, v_percent) |>
    dplyr::left_join(
      fo_tbl |>
        dplyr::select(dplyr::all_ofroup_cols), prey_item, fo_percen,
      by = c(group_cols, "prey_item")
    ) |>
    dplyr::left_join(
      n_tbl |>
        dplyr::select(dplyr::all_of(group_cols), prey_item, n_percent),
      by = c(group_cols, "prey_item")
    |>
    dplyr::mutate(
      v_percent = dplyr::coalesce(v_percent, 0),
      fo_percent = dplyr::coalesce(fo_percent, 0),
      n_percent = dplyr::coalesce(n_percent, 0),
      iri = (n_percent + v_rcent) * fo_percent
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
#### Levin's niche breadth index (B) and standardized Levin's index (BA) ####
calc_levins_breadth <- function(
  df,
  group_cols = NULL,
  diet_cols = NULL,
  id_col = NULL,
  metata_cols = NULL,
  strip_prefix = NULL,
  standardize_by = c("area", "group", "global")
) {
  standardize_by <- match.arg(standardize_)

  i(is.null(group_cols))
    group_cols <- cracter(0)
  }

   (isull(diet_cols)) {
  diet_cols <- attr(df,diet_cols")
  }

  if (is.null(id_col)) {
    id_col attr(df, "id_col")
  }

  if (is.null(mada_co)) {
    metadata_col<- attr(df, "metadatcols")
  }

   (lgth(oup_cols) == 0) {
  stop("At least one grping column is ruired.")
  }

  long_df <- pivot_dieong(
    df = df,
    di_cols = diet_col
  id_l = id_col,
    metada_cols = metadata_co,
    prey_l_ne =prey_item",
    value_coname = "diet_value",
  remove_zero = TR,
    remove_ = TRUE,
    strip_pref= strip_prefix
  )

  grp_key <- group_cols
 diet_summary <- long_df |>
    dplyr::group_by(
      dplyr::ros
        dplyr::all_of(c(group_cols, "prey_item"))
      )
    ) |>
    lyr::summaris
      total_diet_value = sum(diet_value, na. = TR),
      .groups = "op"
    )

  result <- diet_summary |>
    dplyr::group_by(
    dplyr::across(dplyr::all_of(group_cols))
    ) |>
    dplyr::mutate(
      group_total_value sum(total_diet_value, na.rm = TRUE),
      p = total_diet_value / groupotal_value   ) |>
    dplyr::summarise(
      levins_b = 1 / sum(p_i^2, na.rm = TRUE),
      n_prey_used = dplyr::n(),
      .groups = "drop"
    )

  if (standardize_by == "group") {
    result <- result 
      dplyr::mutate(
      n_availab = n_prey_used
      )
  } else if (standardize_by == "area") {
    area_cols <- intersect("sampling_area", group_cols)

    if (length(ar_cols) != 1) {
      stop(
        "stanze_by = 'area' requires 'sampling_area' in group_cols."
    )
    }

    available_<- diet_summary |>
      dplyr::distinct(sag_area, prey_item) |>
      dplyr::count(
        sang_area,
        ne = "n_available"
      )

    result <-lt |>
      dplyr::left_join(
        available_prey,
        by = "sang_area"
       else if (standardize_by == "global") {
   ailable <- diet_summary |>
      dplyr::distinct(preem) |>
      nrow(
    result <- result |>
  dplyr::mutate     n_available = n_available
      )
  }

  result <- result |>
    r::mutate(
    a = dplyr::if_else(
        n_available > 1(levins_b - 1) / (n_available - 1),
        0
        )

  return(result##### Calculate item richn####
calc_item_richness <- function(
  df,
  group_cols = NULL  diet_cols = NULL,
  id_coNULL,
  metadata_coNULL,
  strip_prefix = NULL
) {
  if (is.nullp_cols)) {
    group_cols <- character(0)
  }

  if (is.null(diecols)) {
    diels <- attr(df, "diet_cols"}

  if (is.null(id_col)) {
    id_col  attr(, "id_col")
  }

ifis.null(metadata_col) {
    metadata_ls <- attr(metadataols")
  }

  if (is.null(d_cols) || l(diet_cols) == 0) {
    stop("diet_cols must bsupplied or availae in attr(df, 'dcols').")
  }

  if (length(groucols) > 0) {
    missing_groups <- seiff(grp_cols, names(df
  f (length(missing_grps) > 0) {
      op(
        "The followi group_colwere not found if: ",
        paste(missing_groups, collapse = ", ")
      )
  }
  }

  long_df  pivot_diet_long(
    df = df,
   iet_cols = diet_co,
    id_col = id_col,
    metadata_cs = medata_cols,
    py_nam= "prey_item",
    vue_col_name = "di_value",
    remove_zero TRUE,
   emove_na = TRUE,  strip_prefix = strip_prefix
  )

  result <- long_df |>
    lyr::grp_by(
      dplyr::across(dplyr::all_of(group_cs))
    ) |>
    dyr::summarise(
      item_richness = dplyr::n_distinct(prey_ite,   .groups = "drop"
    )

  return(result)
}
