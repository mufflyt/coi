# Every estimate in Addendum 1, in its order: a table of labels and, for each, a
# function that builds its stack. Nothing is estimated here.
#' @importFrom purrr imap map
#' @noRd
list_added_analyses <- function(records, settings) {
  main_years <- yearly_comparisons(settings$payment_years)
  stack_with <- \(comparisons, ...) stack_comparisons(records, comparisons, settings, ...)
  main_stack <- stack_with(main_years)
  payments <- describe_payments(main_stack, records)
  paid_groups <- \(group_column) {
    groups <- split(payments$npi, payments[[group_column]], drop = TRUE)
    purrr::map(groups, \(group_npis) \() keep_paid_group(main_stack, group_npis))
  }
  event_years <- c(-3, -2, 0, 1, 2, 3)
  history_stack <- \() add_history(main_stack, records)
  list(
    "Figure 1, years from the first payment" = stats::setNames(
      purrr::map(event_years, \(event_year) \()
        stack_with(event_comparisons(settings$payment_years, event_year))),
      as.character(event_years)),
    "Payment type" = paid_groups("payment_type"),
    "Number of payments in the first year" = paid_groups("number_group"),
    "Dollars in the first year" = paid_groups("dollar_group"),
    "Share of the class" = list(
      "Hidden counts as 0" = \() stack_with(main_years, measure = share_of_class(0)),
      "Hidden counts as 10" = \() stack_with(main_years, measure = share_of_class(10))),
    "Subspecialty" = purrr::map(
      c("Urogynecology" = "Urogynecology", "General" = "General"),
      \(kept) \() main_stack[main_stack$subspecialty == kept, ]),
    "Earlier trend in each sensitivity analysis" = list(
      "1 Close to twelve months" = \() stack_with(shift_to_earlier(
        twelve_month_comparisons(settings$payment_years))),
      "2 NPI in the file only" = \() stack_with(
        shift_to_earlier(yearly_comparisons(2017:2021)),
        clean_months = as.Date(c("2016-01-01", "2016-12-01"))),
      "3 All active OBGYNs" = \() stack_with(shift_to_earlier(main_years),
                                              need_bladder_drug = FALSE),
      "4 Before the pandemic" = \() stack_with(
        shift_to_earlier(yearly_comparisons(2015:2018))),
      "5 Doctors who stopped" = \() stack_with(shift_to_earlier(main_years),
                                                keep_stopped = TRUE)),
    "Compared with later-paid doctors only" = list(
      "Main analysis" = \() keep_later_paid(main_stack, records, settings),
      "Earlier trend" = \() keep_later_paid(stack_with(shift_to_earlier(main_years)),
                                            records, settings)),
    "Same Myrbetriq history" = list(
      "Adjusted for history" = history_stack,
      "No visible Myrbetriq in the two years before" = \()
        keep_new_starters(history_stack())),
    "Year of first payment" = purrr::map(year_groups(), \(years_kept) \()
      main_stack[main_stack$comparison_id %in% years_kept, ]),
    "Other outcomes" = list(
      "Any other bladder drug" = \() stack_with(main_years,
                                                 measure = sees_other_bladder_drug),
      "Nitrofurantoin" = \() stack_with(main_years, measure = sees_nitrofurantoin)),
    "Higher cutoff" = list(
      "At least 25 claims" = \() stack_with(main_years, measure = claims_at_least(25)),
      "At least 50 claims" = \() stack_with(main_years, measure = claims_at_least(50))))
}

#' @noRd
year_groups <- function() {
  list("2015" = "2015", "2016" = "2016", "2017" = "2017",
       "2018 to 2021" = as.character(2018:2021))
}
