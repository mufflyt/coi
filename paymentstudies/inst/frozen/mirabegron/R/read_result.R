# The plan's rules for reading the result, in the plan's order of caution.
#' @noRd
read_result <- function(main_result, earlier_trend, smallest_paid_group) {
  points <- \(share) sprintf("%.1f", 100 * share)
  interval <- paste0(points(main_result$difference), " points (95% CI ",
                     points(main_result$low), " to ", points(main_result$high), ")")
  if (is.na(main_result$difference)) return("No estimate: one side is empty.")
  if (main_result$paid_doctors < smallest_paid_group) {
    return(paste0("Pilot estimate only, too few newly paid doctors: ", interval, "."))
  }
  trend_clear <- isTRUE(earlier_trend$low > 0 || earlier_trend$high < 0)
  trend_large <- isTRUE(abs(earlier_trend$difference) > abs(main_result$difference) / 2)
  if (trend_clear || trend_large) {
    return(paste0("Descriptive only, because the groups were already changing ",
                  "differently before the payment: ", interval, "."))
  }
  if (main_result$low > 0 || main_result$high < 0) {
    return(paste0("A first payment was followed by a difference of ", interval,
                  ". This is an association."))
  }
  paste0("No clear difference: ", interval, ". The interval rules out differences ",
         "above ", points(main_result$high), " or below ", points(main_result$low),
         " points.")
}
