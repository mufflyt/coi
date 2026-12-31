#' @importFrom dplyr filter summarise
#' @noRd
crude_difference <- function(stacked) {
  by_year <- stacked |>
    dplyr::summarise(paid_count = sum(.data$paid),
                     gap = mean(.data$change[.data$paid]) - mean(.data$change[!.data$paid]),
                     .by = "comparison_id") |>
    dplyr::filter(!is.na(.data$gap))
  if (nrow(by_year) == 0) return(NA_real_)
  stats::weighted.mean(by_year$gap, by_year$paid_count)
}
