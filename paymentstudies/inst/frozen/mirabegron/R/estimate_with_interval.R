#' @importFrom dplyr n_distinct
#' @importFrom purrr map_dbl
#' @importFrom tibble tibble
#' @noRd
estimate_with_interval <- function(stacked, analysis, settings, verbose) {
  set.seed(settings$random_seed)
  paid <- stacked$paid
  can_estimate <- any(paid) && any(!paid)
  log_step(verbose, analysis, ": ", sum(paid), " newly paid doctors")
  if (can_estimate) {
    design <- build_design(stacked)
    difference <- adjusted_difference(stacked, rep(1, nrow(stacked)), design)
    resampled <- purrr::map_dbl(seq_len(settings$bootstrap_samples), \(sample_number)
      adjusted_difference(stacked, draw_doctor_weights(stacked$npi), design))
    limits <- stats::quantile(resampled, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  } else {
    difference <- NA_real_
    limits <- c(NA_real_, NA_real_)
  }
  tibble::tibble(
    analysis = analysis, paid_doctors = dplyr::n_distinct(stacked$npi[paid]),
    comparison_doctors = dplyr::n_distinct(stacked$npi[!paid]),
    paid_before = mean(stacked$before[paid]), paid_after = mean(stacked$after[paid]),
    comparison_before = mean(stacked$before[!paid]),
    comparison_after = mean(stacked$after[!paid]),
    crude_difference = crude_difference(stacked), difference = difference,
    low = limits[1], high = limits[2])
}
