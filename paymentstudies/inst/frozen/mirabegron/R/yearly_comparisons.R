# One row for each payment year. With the defaults a payment in 2018 is read in
# 2019, measured against 2017, and compared with doctors unpaid through 2019.
#' @importFrom tibble tibble
#' @noRd
yearly_comparisons <- function(payment_years, base_offset = -1, outcome_offset = 1) {
  tibble::tibble(
    comparison_id = as.character(payment_years), payment_year = payment_years,
    first_month = 1, last_month = 12,
    base_year = payment_years + base_offset,
    outcome_year = payment_years + outcome_offset,
    unpaid_through = payment_years + 1,
    active_from = pmin(.data$base_year, payment_years - 1),
    active_through = payment_years + 1)
}
