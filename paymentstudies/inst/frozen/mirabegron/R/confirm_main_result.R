# The lock on the main result: the added analyses start only when the run first
# gives the main result already in the locked table.
#' @importFrom dplyr filter
#' @importFrom readr read_csv
#' @noRd
confirm_main_result <- function(main_result, locked_path) {
  locked <- readr::read_csv(locked_path, show_col_types = FALSE) |>
    dplyr::filter(.data$analysis == "Main analysis")
  same <- nrow(locked) == 1 &&
    as.numeric(locked$paid_doctors) == main_result$paid_doctors &&
    as.numeric(locked$comparison_doctors) == main_result$comparison_doctors &&
    abs(as.numeric(locked$difference) - main_result$difference) < 1e-8
  if (!same) stop("The main result differs from the locked one. Nothing more was run.")
  TRUE
}
