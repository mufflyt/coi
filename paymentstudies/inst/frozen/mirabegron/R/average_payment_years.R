# Models fitted separately for each group of payment years, then averaged by the
# number of paid doctors.
#' @importFrom purrr map map_dbl
#' @importFrom tibble tibble
#' @noRd
average_payment_years <- function(year_stacks, settings) {
  if (length(year_stacks) == 0) {
    return(tibble::tibble(paid_doctors = 0, difference = NA_real_, low = NA_real_,
                          high = NA_real_))
  }
  together <- estimate_together(year_stacks, settings)
  paid_counts <- purrr::map_dbl(year_stacks, \(stacked) sum(stacked$paid))
  shares <- paid_counts / sum(paid_counts)
  averaged <- drop(together$draws %*% shares)
  limits <- stats::quantile(averaged, c(0.025, 0.975), na.rm = TRUE, names = FALSE)
  tibble::tibble(paid_doctors = sum(paid_counts),
                 difference = sum(together$point * shares), low = limits[1],
                 high = limits[2])
}
