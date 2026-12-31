#' @noRd
log_step <- function(verbose, ...) {
  if (isTRUE(verbose)) message("[myrbetriq_study] ", ...)
  invisible(NULL)
}
