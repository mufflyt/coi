# Contact with industry in the calendar year before the payment year, for
# Addendum 2. Comparison doctors are read in the same year.
#' @noRd
contact_columns <- function() c("any_contact", "log_contact", "any_vesicare")

#' @importFrom dplyr coalesce left_join mutate select transmute
#' @noRd
add_contact <- function(stacked, records) {
  year_before <- dplyr::transmute(records$contact_years, .data$npi,
    comparison_id = as.character(.data$contact_year + 1), .data$n_contact,
    .data$n_vesicare)
  stacked |>
    dplyr::left_join(year_before, by = c("npi", "comparison_id"),
                     relationship = "one-to-one") |>
    dplyr::mutate(
      any_contact = as.numeric(dplyr::coalesce(.data$n_contact, 0) > 0),
      log_contact = log1p(dplyr::coalesce(.data$n_contact, 0)),
      any_vesicare = as.numeric(dplyr::coalesce(.data$n_vesicare, 0) > 0)) |>
    dplyr::select(-"n_contact", -"n_vesicare")
}

#' @importFrom dplyr filter
#' @noRd
keep_in_contact <- function(with_contact) {
  dplyr::filter(with_contact, .data$any_contact == 1)
}
