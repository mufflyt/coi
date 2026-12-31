#' @importFrom readr write_csv
#' @noRd
write_table <- function(group_totals, table_name, table_folder, verbose) {
  dir.create(table_folder, showWarnings = FALSE, recursive = TRUE)
  table_path <- file.path(table_folder, paste0(table_name, ".csv"))
  readr::write_csv(group_totals, table_path)
  log_step(verbose, "Wrote ", normalizePath(table_path))
  invisible(table_path)
}
