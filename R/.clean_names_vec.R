### Clean column names ###
.clean_names_vec <- function(x) {
  x |>
    trimws() |>
    tolower() |>
    gsub("[^a-z0-9]+", "_", x = _) |>
    gsub("_+", "_", x = _) |>
    gsub("^_|_$", "", x = _)
}