# The checks in the mirabegron plan. The full run goes no further when one fails.
# Vesicare stays in the "Agreement" check whatever the drug, because it tests the link
# between payments and doctors, and only the 2019 files' Vesicare list is at hand. It is
# left out when the reference list has no such column.
#' @importFrom dplyr filter group_by mutate summarise
#' @importFrom tibble tribble
#' @noRd
run_stop_checks <- function(records, settings, verbose, trial = FALSE) {
  payment_year <- as.integer(format(records$payment_months$payment_month, "%Y"))
  list_npis <- records$reference_doctors$npi
  paid_npis <- unique(records$payment_months$npi[
    payment_year <= 2019 & records$payment_months$n_payments > 0])
  vesicare_in_list <- records$reference_doctors$vesicare_2019_files %in% 1
  vesicare_before <- list_npis[vesicare_in_list]
  vesicare_now <- unique(records$payment_months$npi[
    payment_year <= 2017 & records$payment_months$n_vesicare > 0])
  payment_years_seen <- unique(payment_year[records$payment_months$n_drug > 0])
  claim_years_seen <- unique(records$doctor_years$service_year[
    records$doctor_years$drug_claims > 0])
  no_payments <- setdiff(settings$payment_years, payment_years_seen)
  no_claims <- setdiff(settings$years_with_claims, claim_years_seen)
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
    "Both sides", length(no_payments) + length(no_claims), "0", NA) |>
    dplyr::mutate(
      measured = round(as.numeric(.data$measured), 4),
      passed = dplyr::case_when(
        .data$must_be == "0" ~ .data$measured == 0,
        .default = .data$measured >= as.numeric(sub("at least ", "", .data$must_be))),
      passed = .data$passed %in% TRUE)
  if (!any(vesicare_in_list)) checks <- dplyr::filter(checks, .data$check != "Agreement")
  if (trial) checks <- dplyr::filter(checks,
                                     .data$check %in% c("Duplicates", "Joins", "Link"))
  checks$detail <- ifelse(checks$check == "Both sides" & !checks$passed, paste0(
    "no payment about the drug in ", show_names(no_payments), "; no visible claim in ",
    show_names(no_claims), ". Check the names or choose other payment_years"), "")
  log_table(verbose, "Stop checks", checks)
  checks
}

#' @importFrom assertthat assert_that
#' @noRd
stop_if_failed <- function(checks) {
  assertthat::assert_that(all(checks$passed),
    msg = paste("Stopped before any result. Failed:",
                paste(checks$check[!checks$passed], collapse = ", "),
                paste(checks$detail[!checks$passed], collapse = " ")))
  invisible(checks)
}
