# A share that stands for 1 to 10 doctors is hidden, like the count itself.
#' @importFrom dplyr mutate
#' @noRd
hide_small_shares <- function(estimates) {
  hide <- \(share, doctors) {
    standing_for <- round(share * doctors)
    ifelse(standing_for >= 1 & standing_for <= 10, NA_real_, share)
  }
  dplyr::mutate(estimates,
    paid_before = hide(.data$paid_before, .data$paid_doctors),
    paid_after = hide(.data$paid_after, .data$paid_doctors),
    comparison_before = hide(.data$comparison_before, .data$comparison_doctors),
    comparison_after = hide(.data$comparison_after, .data$comparison_doctors))
}
