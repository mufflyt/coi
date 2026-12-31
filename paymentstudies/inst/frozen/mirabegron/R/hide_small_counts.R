# Groups of 1 to 10 doctors are never written out as numbers.
#' @importFrom dplyr across all_of mutate if_else
#' @noRd
hide_small_counts <- function(group_totals, count_columns) {
  dplyr::mutate(group_totals, dplyr::across(dplyr::all_of(count_columns), \(count)
    dplyr::if_else(count >= 1 & count <= 10, "1 to 10", as.character(count))))
}
