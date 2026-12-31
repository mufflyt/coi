# Newly paid doctors only, for Addendum 2. "paid" is turned into "first paid from
# January to June", so the plan's estimate compares early with late within each
# calendar year.
#' @importFrom dplyr filter left_join mutate select
#' @noRd
stack_early_and_late <- function(records, comparisons, settings, last_early_month = 6) {
  first_months <- find_first_payments(records$payment_months, "n_myrbetriq",
                                      settings$clean_months) |>
    dplyr::select("npi", "first_payment_month")
  stack_comparisons(records, comparisons, settings) |>
    dplyr::filter(.data$paid) |>
    dplyr::left_join(first_months, by = "npi", relationship = "many-to-one") |>
    dplyr::mutate(paid = .data$first_payment_month <= last_early_month) |>
    dplyr::select(-"first_payment_month")
}
