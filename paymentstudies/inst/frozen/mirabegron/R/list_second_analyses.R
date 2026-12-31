# The stacks of Addendum 2, parts 1 and 2. Nothing is estimated here.
#' @importFrom purrr map
#' @noRd
stack_contact <- function(records, settings) {
  adjusted <- purrr::map(
    list(main = yearly_comparisons(settings$payment_years),
         last_drift = yearly_comparisons(settings$payment_years, -2, -1),
         first_drift = yearly_comparisons(settings$payment_years[-1], -3, -2)),
    \(comparisons) add_contact(stack_comparisons(records, comparisons, settings), records))
  list("1a Adjusted" = adjusted,
       "1b Only doctors in contact" = purrr::map(adjusted, keep_in_contact))
}

#' @noRd
list_timing <- function(records, settings) {
  stack_with <- \(comparisons) \() stack_early_and_late(records, comparisons, settings)
  list("2a Payment year" = stack_with(event_comparisons(settings$payment_years, 0)),
       "2b Year after" = stack_with(yearly_comparisons(settings$payment_years)),
       "2c Earlier trend" = stack_with(yearly_comparisons(settings$payment_years, -2, -1)))
}
