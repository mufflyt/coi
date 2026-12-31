# First payment of one kind for each doctor, and whether it fell in the clean
# period. Months before the clean period are ignored.
#' @importFrom dplyr filter summarise
#' @noRd
find_first_payments <- function(payment_months, exposure, clean_months) {
  payment_months |>
    dplyr::filter(.data[[exposure]] > 0, .data$payment_month >= clean_months[1]) |>
    dplyr::summarise(first_payment = min(.data$payment_month), .by = "npi") |>
    dplyr::mutate(paid_in_clean_period = .data$first_payment <= clean_months[2],
                  first_payment_year = as.integer(format(.data$first_payment, "%Y")),
                  first_payment_month = as.integer(format(.data$first_payment, "%m")))
}
