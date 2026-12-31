# Reads a CSV that pairs CMS profile IDs with NPIs: CMS's own profile supplement
# or OP_Matched, the 2021 match by name from 2.1_Match_OP_NPPES.R.
#' @importFrom assertthat assert_that
#' @importFrom dplyr distinct filter transmute
#' @importFrom readr cols read_csv
#' @noRd
read_link_file <- function(link_path) {
  profile_names <- c("Covered_Recipient_Profile_ID", "Physician_Profile_ID",
                     "profile_id", "PPI")
  npi_names <- c("Covered_Recipient_NPI", "NPI", "npi")
  available_columns <- names(readr::read_csv(link_path, n_max = 0,
                                             show_col_types = FALSE))
  profile_column <- intersect(profile_names, available_columns)[1]
  npi_column <- intersect(npi_names, available_columns)[1]
  assertthat::assert_that(!is.na(profile_column), !is.na(npi_column),
    msg = paste(basename(link_path), "needs a profile ID column and an NPI column"))
  readr::read_csv(link_path, col_types = readr::cols(.default = "c"),
                  col_select = dplyr::all_of(c(profile_column, npi_column)),
                  progress = FALSE) |>
    dplyr::transmute(profile_id = trimws(.data[[profile_column]]),
                     npi = trimws(.data[[npi_column]])) |>
    dplyr::filter(nchar(.data$npi) == 10, nchar(.data$profile_id) > 0) |>
    dplyr::distinct()
}
