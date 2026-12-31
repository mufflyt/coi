# Part 1 of Addendum 4. Every point uses the same doctors: active in each year from
# four before the payment to one after, and compared with doctors unpaid through
# the year after.
#' @noRd
long_trend_years <- function() c(-4, -3, -2, 0, 1)

#' @noRd
long_payment_years <- function() 2017:2021

#' @importFrom dplyr mutate
#' @noRd
fixed_group_comparisons <- function(payment_years, event_year) {
  yearly_comparisons(payment_years, -1, event_year) |>
    dplyr::mutate(unpaid_through = payment_years + 1,
                  active_from = payment_years + min(long_trend_years()),
                  active_through = payment_years + max(long_trend_years()))
}
