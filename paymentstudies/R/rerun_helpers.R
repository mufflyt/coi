# Small helpers shared by the rerun functions.

#' @noRd
tell_step <- function(verbose, ...) {
  if (isTRUE(verbose)) message("[paymentstudies] ", ...)
  invisible(NULL)
}

#' @importFrom assertthat assert_that is.string
#' @noRd
check_study_name <- function(study) {
  assertthat::assert_that(assertthat::is.string(study),
                          study %in% c("mirabegron", "imvexxy"),
                          msg = "study must be \"mirabegron\" or \"imvexxy\".")
  invisible(TRUE)
}

# A file or folder that comes with the package, installed or loaded from its folder.
#' @importFrom assertthat assert_that
#' @noRd
package_path <- function(...) {
  found <- system.file(..., package = "paymentstudies")
  assertthat::assert_that(nzchar(found), msg = paste(
    "The package is missing", file.path(...), "- install it again."))
  found
}

# One fingerprint for all the code of a study. The files are put in an order that is the
# same on every computer. Sorting them the way each computer likes gave the same code two
# different fingerprints.
#' @importFrom purrr map
#' @importFrom tools md5sum
#' @noRd
fingerprint_code <- function(code_folder) {
  code_files <- list.files(file.path(code_folder, c("existing", "R")), "[.]R$",
                           full.names = TRUE)
  names_in_study <- paste0(basename(dirname(code_files)), "/", basename(code_files))
  in_order <- code_files[order(tolower(names_in_study), method = "radix")]
  code_lines <- unlist(purrr::map(in_order, \(code_file)
    readLines(code_file, encoding = "UTF-8", warn = FALSE)))
  one_file <- tempfile(fileext = ".txt")
  on.exit(unlink(one_file))
  open_file <- file(one_file, "wb")
  writeLines(enc2utf8(code_lines), open_file, sep = "\n", useBytes = TRUE)
  close(open_file)
  unname(tools::md5sum(one_file))
}

# The code of each finished study. Imvexxy's is the one written down by its own run.
#' @noRd
known_code <- function() {
  c(mirabegron = "010d57609173d53ae6f2148885720b80", imvexxy = "c54a27fa050f48447de877c95f5e4a6c")
}

# Size and fingerprint of every input. A database can hold over 20 GB, so its
# fingerprint is read only when asked for.
#' @importFrom purrr map_chr
#' @importFrom tibble tibble
#' @importFrom tools md5sum
#' @noRd
describe_inputs <- function(reference_path, link_paths, database_paths,
                            fingerprint_databases = FALSE) {
  paths <- c(reference_path, link_paths, unname(database_paths))
  is_database <- rep(c(FALSE, TRUE), c(1 + length(link_paths), length(database_paths)))
  tibble::tibble(
    input = c("reference list", if (length(link_paths) > 0)
      paste("link file", seq_along(link_paths)), paste("database:", names(database_paths))),
    file = basename(paths), bytes = file.size(paths),
    fingerprint = purrr::map_chr(seq_along(paths), \(place)
      if (is_database[place] && !fingerprint_databases) "not read" else
        unname(tools::md5sum(paths[place]))))
}

# Tables that leave a study hold group totals only. A field that looks like a ten-digit
# NPI stops everything.
#' @importFrom purrr keep
#' @importFrom stringr str_detect
#' @noRd
find_identifiers <- function(table_folder) {
  table_paths <- list.files(table_folder, "[.]csv$", full.names = TRUE, recursive = TRUE)
  purrr::keep(table_paths, \(table_path) {
    fields <- unlist(strsplit(readLines(table_path, warn = FALSE), "[,\"]"))
    any(stringr::str_detect(trimws(fields), "^[12][0-9]{9}$"))
  })
}
