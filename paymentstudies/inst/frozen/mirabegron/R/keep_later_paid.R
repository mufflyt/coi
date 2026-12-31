# Comparison doctors who had a first Myrbetriq payment later, up to the last year
# loaded. Every comparison doctor is already unpaid through the outcome year.
#' @importFrom dplyr filter
#' @noRd
keep_later_paid <- function(stacked, records, settings) {
  ever_paid <- find_first_payments(records$payment_months, "n_myrbetriq",
                                   settings$clean_months)$npi
  dplyr::filter(stacked, .data$paid | .data$npi %in% ever_paid)
}
