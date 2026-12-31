# One row for each doctor: traits, early claim counts and first payment.
#' @importFrom dplyr coalesce filter left_join mutate summarise
#' @noRd
describe_doctors <- function(records, settings, exposure, clean_months) {
  early_claims <- records$doctor_years |>
    dplyr::filter(.data$service_year %in% settings$eligibility_years) |>
    dplyr::summarise(early_bladder_claims = mean(.data$bladder_claims),
                     early_total_claims = mean(.data$total_claims), .by = "npi")
  records$doctor_traits |>
    dplyr::left_join(early_claims, by = "npi", relationship = "one-to-one") |>
    dplyr::left_join(find_first_payments(records$payment_months, exposure, clean_months),
                     by = "npi", relationship = "one-to-one") |>
    dplyr::mutate(
      early_bladder_claims = dplyr::coalesce(.data$early_bladder_claims, 0),
      log_bladder_claims = log1p(.data$early_bladder_claims),
      log_total_claims = log1p(dplyr::coalesce(.data$early_total_claims, 0)),
      paid_in_clean_period = dplyr::coalesce(.data$paid_in_clean_period, FALSE))
}
