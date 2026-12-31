# Payments whose measured year is close to the next twelve months: October to
# December read in the next year, January to March read in the same year.
#' @importFrom dplyr bind_rows mutate
#' @noRd
twelve_month_comparisons <- function(payment_years) {
  late_payments <- yearly_comparisons(payment_years) |>
    dplyr::mutate(first_month = 10, comparison_id = paste(.data$comparison_id, "Q4"))
  early_payments <- yearly_comparisons(payment_years, outcome_offset = 0) |>
    dplyr::mutate(last_month = 3, unpaid_through = .data$payment_year,
                  active_through = .data$payment_year,
                  comparison_id = paste(.data$comparison_id, "Q1"))
  dplyr::bind_rows(late_payments, early_payments)
}
