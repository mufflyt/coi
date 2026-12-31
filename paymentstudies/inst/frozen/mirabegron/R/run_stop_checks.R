# The checks in the plan. The full run goes no further when one fails.
#' @importFrom dplyr filter group_by mutate summarise
#' @importFrom tibble tribble
#' @noRd
run_stop_checks <- function(records, settings, verbose, trial = FALSE) {
  payment_year <- as.integer(format(records$payment_months$payment_month, "%Y"))
  list_npis <- records$reference_doctors$npi
  paid_npis <- unique(records$payment_months$npi[
    payment_year <= 2019 & records$payment_months$n_payments > 0])
  vesicare_before <- list_npis[records$reference_doctors$vesicare_2019_files %in% 1]
  vesicare_now <- unique(records$payment_months$npi[
    payment_year <= 2017 & records$payment_months$n_vesicare > 0])
  payment_years_seen <- unique(payment_year[records$payment_months$n_myrbetriq > 0])
  claim_years_seen <- unique(records$doctor_years$service_year[
    records$doctor_years$myrbetriq_claims > 0])
  empty_years <- length(setdiff(settings$payment_years, payment_years_seen)) +
    length(setdiff(settings$data_years, claim_years_seen))
  checks <- tibble::tribble(
    ~check, ~measured, ~must_be, ~passed,
    "Duplicates", anyDuplicated(records$doctor_years[c("npi", "service_year")]) +
      anyDuplicated(records$payment_months[c("npi", "payment_month")]), "0", NA,
    "Joins", records$link_summary$repeated, "0", NA,
    "Link", records$link_summary$linked / records$link_summary$profiles,
    paste("at least", settings$smallest_link_share), NA,
    "Share paid", mean(list_npis %in% paid_npis),
    paste("at least", settings$smallest_paid_share), NA,
    "Agreement", mean(vesicare_before %in% vesicare_now),
    paste("at least", settings$smallest_vesicare_agreement), NA,
    "Both sides", empty_years, "0", NA) |>
    dplyr::mutate(
      measured = round(as.numeric(.data$measured), 4),
      passed = dplyr::case_when(
        .data$must_be == "0" ~ .data$measured == 0,
        .default = .data$measured >= as.numeric(sub("at least ", "", .data$must_be))),
      passed = .data$passed %in% TRUE)
  if (trial) checks <- dplyr::filter(checks,
                                     .data$check %in% c("Duplicates", "Joins", "Link"))
  log_table(verbose, "Stop checks", checks)
  checks
}
