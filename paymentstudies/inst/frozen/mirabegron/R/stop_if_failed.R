#' @importFrom assertthat assert_that
#' @noRd
stop_if_failed <- function(checks) {
  assertthat::assert_that(all(checks$passed),
    msg = paste("Stopped before any result. Failed:",
                paste(checks$check[!checks$passed], collapse = ", ")))
  invisible(checks)
}
