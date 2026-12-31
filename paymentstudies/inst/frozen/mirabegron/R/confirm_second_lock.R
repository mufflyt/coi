# With the new files loaded, first payments in 2015 to 2021 must give the main
# analysis again, doctor by doctor. The bootstrap needs no repeat after that.
#' @importFrom dplyr arrange
#' @noRd
confirm_second_lock <- function(later_records, main_stack, settings) {
  in_order <- \(stacked) as.data.frame(dplyr::arrange(stacked, .data$comparison_id,
                                                      .data$npi))
  again <- stack_comparisons(later_records, yearly_comparisons(settings$payment_years),
                             settings)
  if (!isTRUE(all.equal(in_order(again), in_order(main_stack)))) {
    stop("The new files changed the main analysis of 2015 to 2021. ",
         "Nothing more was run.")
  }
  TRUE
}
