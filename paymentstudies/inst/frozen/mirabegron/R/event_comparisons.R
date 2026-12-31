# Figure 1 of Addendum 1. One row for each payment year whose files reach the
# wanted year, always measured against the year before the payment. Doctors are
# active from the first to the last year used, and comparison doctors stay unpaid
# through the last one.
#' @importFrom dplyr mutate
#' @noRd
event_comparisons <- function(payment_years, event_year, first_year = 2013,
                              last_year = 2022) {
  measured_year <- payment_years + event_year
  in_files <- measured_year >= first_year & measured_year <= last_year
  yearly_comparisons(payment_years[in_files], -1, event_year) |>
    dplyr::mutate(
      unpaid_through = pmax(.data$unpaid_through, .data$outcome_year),
      active_from = pmin(.data$active_from, .data$outcome_year),
      active_through = pmax(.data$active_through, .data$outcome_year))
}
