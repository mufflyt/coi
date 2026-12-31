# Helpers shared by the four figures.

# The folder of the paper's tables: inside the installed package, or inst/extdata when
# the files are sourced from the package's own folder.
#' @noRd
find_table <- function(table_name, input_folder = NULL) {
  assertthat::assert_that(is.null(input_folder) || assertthat::is.string(input_folder),
                          msg = "input_folder must be one path, or NULL.")
  folders <- if (is.null(input_folder)) {
    c(system.file("extdata", package = "paymentstudies"), file.path("inst", "extdata"))
  } else {
    input_folder
  }
  paths <- file.path(folders[folders != ""], table_name)
  found <- paths[file.exists(paths)]
  assertthat::assert_that(length(found) > 0, msg = paste0(
    "Could not find ", table_name, " in ", paste(folders, collapse = " or "), "."))
  found[1]
}

#' @noRd
read_paper_table <- function(table_name, input_folder = NULL) {
  readr::read_csv(find_table(table_name, input_folder), show_col_types = FALSE)
}

# Writes the PDF and the PNG. `tell` prints each step.
#' @noRd
save_figure_files <- function(figure, file_stem, width_inches, height_inches,
                              resolution_dpi, tell = \(...) invisible(NULL)) {
  dir.create(dirname(file_stem), recursive = TRUE, showWarnings = FALSE)
  files <- paste0(file_stem, c(".pdf", ".png"))
  save_pdf(figure, files[1], width_inches, height_inches, tell)
  ggplot2::ggsave(files[2], figure, width = width_inches, height = height_inches,
                  dpi = resolution_dpi, device = ragg::agg_png, bg = "white")
  assertthat::assert_that(all(file.exists(files)), all(file.size(files) > 0),
                          msg = "A figure file was not written.")
  files
}

# The cairo device draws a real minus sign. A Mac without XQuartz has no cairo, so its own
# PDF device takes over there.
#' @noRd
save_pdf <- function(figure, pdf_path, width_inches, height_inches, tell,
                     pdf_device = grDevices::cairo_pdf) {
  draw_with <- \(device) {
    ggplot2::ggsave(pdf_path, figure, width = width_inches, height = height_inches,
                    device = device, bg = "white")
    file.exists(pdf_path) && file.size(pdf_path) > 0
  }
  worked <- tryCatch(draw_with(pdf_device), error = \(problem) FALSE,
                     warning = \(problem) FALSE)
  if (worked) return(invisible(pdf_path))
  tell("The cairo PDF device is not available, so another one is used")
  spare_device <- if (Sys.info()[["sysname"]] == "Darwin") {
    \(filename, ...) grDevices::quartz(file = filename, type = "pdf", ...)
  } else {
    grDevices::pdf
  }
  draw_with(spare_device)
  invisible(pdf_path)
}

# A label without a border. ggplot2 4.0 renamed the setting.
#' @noRd
flat_label <- function(...) {
  no_border <- if (utils::packageVersion("ggplot2") >= "4.0.0") {
    list(linewidth = 0)
  } else {
    list(label.size = 0)
  }
  do.call(ggplot2::geom_label, c(list(...), no_border))
}

# One decimal, a real minus sign, and never "-0.0".
#' @noRd
show_number <- function(values) {
  rounded <- sprintf("%.1f", values)
  rounded <- ifelse(rounded == "-0.0", "0.0", rounded)
  stringr::str_replace(rounded, "^-", "\u2212")
}

#' @noRd
check_columns <- function(checked_table, table_name, needed) {
  assertthat::assert_that(is.data.frame(checked_table),
                          msg = paste(table_name, "must be a data frame."))
  absent <- setdiff(needed, names(checked_table))
  assertthat::assert_that(length(absent) == 0, msg = paste0(
    table_name, " lacks these columns: ", paste(absent, collapse = ", ")))
  assertthat::assert_that(nrow(checked_table) > 0, !anyNA(checked_table[needed]),
                          msg = paste(table_name, "is empty or has missing values."))
}
