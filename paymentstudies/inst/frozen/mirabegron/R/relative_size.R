# The share of paid doctors prescribing after the payment, divided by the share
# expected without the difference.
#' @importFrom purrr map_dbl
#' @importFrom tibble tibble
#' @noRd
relative_size <- function(stacked, settings) {
  set.seed(settings$random_seed)
  design <- build_design(stacked)
  ratio_of <- \(doctor_weights) {
    after <- stats::weighted.mean(stacked$after[stacked$paid],
                                  doctor_weights[stacked$paid])
    expected <- after - adjusted_difference(stacked, doctor_weights, design)
    c(ratio = after / expected, after = after, expected = expected)
  }
  point <- ratio_of(rep(1, nrow(stacked)))
  resampled <- purrr::map_dbl(seq_len(settings$bootstrap_samples), \(sample_number)
    ratio_of(draw_doctor_weights(stacked$npi))[["ratio"]])
  limits <- stats::quantile(resampled, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  tibble::tibble(paid_after = point[["after"]], expected_after = point[["expected"]],
                 ratio = point[["ratio"]], low = limits[1], high = limits[2])
}
