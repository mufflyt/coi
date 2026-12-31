# The earlier-trend version of any set of comparisons: the same doctors' groups,
# read from two years before the payment to one year before.
#' @importFrom dplyr mutate
#' @noRd
shift_to_earlier <- function(comparisons) {
  dplyr::mutate(comparisons, base_year = .data$payment_year - 2,
                outcome_year = .data$payment_year - 1, active_from = .data$base_year)
}
