#' @importFrom dplyr arrange summarise
#' @noRd
count_yearly_groups <- function(main_stack) {
  main_stack |>
    dplyr::summarise(paid_doctors = sum(.data$paid),
                     comparison_doctors = sum(!.data$paid), .by = "comparison_id") |>
    dplyr::arrange(.data$comparison_id)
}
