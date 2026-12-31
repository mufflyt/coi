#' @importFrom dplyr filter n_distinct
#' @importFrom tibble tribble
#' @noRd
count_study_flow <- function(records, main_stack, settings) {
  doctors <- describe_doctors(records, settings, "n_myrbetriq", settings$clean_months)
  has_bladder_drug <- dplyr::filter(doctors, .data$early_bladder_claims > 0)
  not_paid_early <- dplyr::filter(has_bladder_drug, !.data$paid_in_clean_period)
  tibble::tribble(
    ~step, ~doctors,
    "OBGYNs with any visible Part D row, 2013 to 2022", nrow(doctors),
    "Visible bladder drug row in 2013 or 2014", nrow(has_bladder_drug),
    "No Myrbetriq payment in the clean period", nrow(not_paid_early),
    "First Myrbetriq payment in 2015 to 2021",
    sum(not_paid_early$first_payment_year %in% settings$payment_years),
    "Newly paid and active, main analysis",
    dplyr::n_distinct(main_stack$npi[main_stack$paid]),
    "Comparison doctors, main analysis",
    dplyr::n_distinct(main_stack$npi[!main_stack$paid]))
}
