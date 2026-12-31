# Doctors with no Part D row in 2013 or 2014, whose early claims the plan counts as
# zero. Reported so that nobody has to guess how often it happens.
#' @importFrom purrr imap list_rbind
#' @importFrom tibble tibble
#' @noRd
count_missing_early <- function(records, settings) {
  early_doctors <- unique(records$doctor_years$npi[
    records$doctor_years$service_year %in% settings$eligibility_years])
  purrr::imap(c("Main analysis" = TRUE, "3 All active OBGYNs" = FALSE),
    \(need_bladder_drug, analysis) {
      in_analysis <- unique(stack_comparisons(
        records, yearly_comparisons(settings$payment_years), settings,
        need_bladder_drug = need_bladder_drug)$npi)
      tibble::tibble(analysis = analysis, doctors = length(in_analysis),
                     no_early_row = sum(!in_analysis %in% early_doctors))
    }) |> purrr::list_rbind()
}
