# Myrbetriq history for the same-history analysis of Addendum 1: visible one and
# two years before the payment, and claims the year before. Doctors must have been
# active two years before as well.
#' @noRd
history_columns <- function() {
  c("seen_one_before", "seen_two_before", "seen_both_before", "log_claims_before")
}

#' @importFrom dplyr inner_join mutate select transmute
#' @noRd
add_history <- function(stacked, records) {
  years_back <- \(n_back) dplyr::transmute(records$doctor_years, .data$npi,
    comparison_id = as.character(.data$service_year + n_back),
    claims = .data$myrbetriq_claims)
  stacked |>
    dplyr::inner_join(years_back(1), by = c("npi", "comparison_id"),
                      relationship = "one-to-one") |>
    dplyr::inner_join(years_back(2), by = c("npi", "comparison_id"),
                      relationship = "one-to-one", suffix = c("_one", "_two")) |>
    dplyr::mutate(seen_one_before = as.numeric(.data$claims_one > 0),
                  seen_two_before = as.numeric(.data$claims_two > 0),
                  seen_both_before = .data$seen_one_before * .data$seen_two_before,
                  log_claims_before = log1p(.data$claims_one)) |>
    dplyr::select(-"claims_one", -"claims_two")
}

# Doctors with no visible Myrbetriq in either year before the payment.
#' @importFrom dplyr filter
#' @noRd
keep_new_starters <- function(with_history) {
  dplyr::filter(with_history, .data$seen_one_before == 0, .data$seen_two_before == 0)
}
