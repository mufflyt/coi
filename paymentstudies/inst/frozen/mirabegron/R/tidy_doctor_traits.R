#' @importFrom dplyr arrange case_when distinct left_join transmute
#' @importFrom stringr str_detect
#' @noRd
tidy_doctor_traits <- function(doctor_years, reference_doctors) {
  doctor_years |>
    dplyr::arrange(.data$npi, .data$service_year) |>
    dplyr::distinct(.data$npi, .keep_all = TRUE) |>
    dplyr::left_join(reference_doctors, by = "npi", relationship = "one-to-one") |>
    dplyr::transmute(
      .data$npi,
      subspecialty = dplyr::case_when(
        stringr::str_detect(.data$subspecialty, "Pelvic|Urogyn") ~ "Urogynecology",
        is.na(.data$subspecialty) | .data$subspecialty == "Generalist" ~ "General",
        .default = "Other"),
      gender = dplyr::if_else(.data$gender %in% c("F", "M"), .data$gender, "Unknown"),
      region = name_region(.data$state))
}
