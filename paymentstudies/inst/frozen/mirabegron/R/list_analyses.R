# The main analysis, the earlier-trend check and the plan's six sensitivity
# analyses, in the plan's order.
#' @noRd
list_analyses <- function(records, settings) {
  stack_with <- \(comparisons, ...) stack_comparisons(records, comparisons, settings, ...)
  main_years <- yearly_comparisons(settings$payment_years)
  list(
    "Main analysis" = \() stack_with(main_years),
    "Earlier trend" = \() stack_with(yearly_comparisons(settings$payment_years, -2, -1)),
    "1 Close to twelve months" = \()
      stack_with(twelve_month_comparisons(settings$payment_years)),
    "2 NPI in the file only" = \()
      stack_with(yearly_comparisons(2017:2021),
                 clean_months = as.Date(c("2016-01-01", "2016-12-01"))),
    "3 All active OBGYNs" = \() stack_with(main_years, need_bladder_drug = FALSE),
    "4 Before the pandemic" = \() stack_with(yearly_comparisons(2015:2018)),
    "5 Doctors who stopped" = \() stack_with(main_years, keep_stopped = TRUE),
    "6 False test" = \() stack_with(main_years, exposure = "n_other"))
}
