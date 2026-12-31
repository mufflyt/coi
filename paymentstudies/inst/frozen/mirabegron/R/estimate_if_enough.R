# The plan's estimate, or only the counts when either side is too small.
#' @importFrom dplyr across all_of mutate n_distinct
#' @noRd
estimate_if_enough <- function(stacked, analysis, settings, verbose,
                               smallest_subgroup = 50) {
  paid_doctors <- dplyr::n_distinct(stacked$npi[stacked$paid])
  comparison_doctors <- dplyr::n_distinct(stacked$npi[!stacked$paid])
  if (min(paid_doctors, comparison_doctors) >= smallest_subgroup) {
    return(estimate_with_interval(stacked, analysis, settings, verbose))
  }
  log_step(verbose, analysis, ": too few doctors for an estimate")
  tibble::tibble(analysis = analysis, paid_doctors = paid_doctors,
                 comparison_doctors = comparison_doctors, paid_before = NA_real_,
                 paid_after = NA_real_, comparison_before = NA_real_,
                 comparison_after = NA_real_, crude_difference = NA_real_,
                 difference = NA_real_, low = NA_real_, high = NA_real_)
}
