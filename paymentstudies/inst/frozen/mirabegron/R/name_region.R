#' @importFrom dplyr case_when
#' @noRd
name_region <- function(state_code) {
  census_region <- as.character(datasets::state.region)[
    match(state_code, datasets::state.abb)]
  dplyr::case_when(state_code == "DC" ~ "South",
                   census_region == "North Central" ~ "Midwest",
                   is.na(census_region) ~ "Other", .default = census_region)
}
