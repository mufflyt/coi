# Change in the outcome for doctors active in every year the comparison needs. A
# doctor with no Part D row in a year was not active. The outcome is visible
# Myrbetriq prescribing unless an Addendum 1 analysis asks for another.
#' @importFrom dplyr filter mutate summarise
#' @noRd
measure_changes <- function(doctor_years, comparison, keep_stopped,
                            measure = sees_myrbetriq) {
  needed_years <- seq(comparison$active_from,
                      if (keep_stopped) comparison$payment_year else
                        comparison$active_through)
  value_in <- \(measured, in_year) if (is.logical(measured)) any(measured[in_year]) else
    sum(measured[in_year])
  doctor_years |>
    dplyr::filter(.data$service_year %in% union(needed_years, comparison$outcome_year)) |>
    dplyr::mutate(measured = measure(doctor_years[
      doctor_years$service_year %in% union(needed_years, comparison$outcome_year), ])) |>
    dplyr::summarise(
      active_years = sum(.data$service_year %in% needed_years),
      before = value_in(.data$measured, .data$service_year == comparison$base_year),
      after = value_in(.data$measured, .data$service_year == comparison$outcome_year),
      .by = "npi") |>
    dplyr::filter(.data$active_years == length(needed_years),
                  !is.na(.data$before), !is.na(.data$after)) |>
    dplyr::mutate(change = as.numeric(.data$after) - as.numeric(.data$before))
}
