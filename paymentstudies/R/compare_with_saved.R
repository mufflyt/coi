#' Compare the tables of a rerun with the saved ones
#'
#' Goes through every CSV table of two folders and says whether the values are the same.
#' Numbers may differ by a very small tolerance, because two computers can round the last
#' digits differently. Everything else must be equal. It reports how many values differ
#' and by how much, never the values, so no hidden count is shown.
#'
#' @param new_folder Character. The folder with the new tables.
#' @param saved_folder Character. The folder with the saved tables.
#' @param tolerance Number. The largest difference that still counts as the same: that
#'   much for numbers up to 1, and that share of the number above 1.
#' @param only_saved_rows Logical. TRUE when the saved tables hold only some of the
#'   tables and rows. What is new is then left alone.
#' @param verbose Logical. TRUE logs the folders and the finding for each table.
#'
#' @return A tibble with one row for each table: table, values_compared,
#'   values_different, largest_difference and finding, which is "same", "different",
#'   "missing" (not in the new folder) or "new" (not in the saved one).
#'
#' @importFrom assertthat assert_that is.flag is.number is.string
#' @importFrom dplyr bind_rows
#' @importFrom purrr map pwalk
#' @importFrom readr cols read_csv
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' # Two small folders to compare.
#' saved_folder <- tempfile("saved")
#' new_folder <- tempfile("new")
#' dir.create(saved_folder)
#' dir.create(new_folder)
#' saved_rows <- data.frame(analysis = c("Main analysis", "Earlier trend"),
#'                          difference = c(0.1027, 0.0215))
#' readr::write_csv(saved_rows, file.path(saved_folder, "estimates.csv"))
#'
#' # 1. The same numbers, apart from the last digits.
#' new_rows <- saved_rows
#' new_rows$difference <- new_rows$difference + 1e-9
#' readr::write_csv(new_rows, file.path(new_folder, "estimates.csv"))
#' compare_with_saved(
#'   new_folder = new_folder, saved_folder = saved_folder, tolerance = 1e-6,
#'   only_saved_rows = FALSE, verbose = TRUE
#' )$finding
#' #> [paymentstudies] same: estimates.csv, 4 values
#' #> [1] "same"
#'
#' # 2. The same tables with no tolerance at all.
#' compare_with_saved(
#'   new_folder = new_folder, saved_folder = saved_folder, tolerance = 0,
#'   only_saved_rows = FALSE, verbose = FALSE
#' )$values_different
#' #> [1] 2
#'
#' # 3. The new run has one more analysis, and only the saved rows are compared.
#' more_rows <- rbind(new_rows, data.frame(analysis = "Extra", difference = 0.5))
#' readr::write_csv(more_rows, file.path(new_folder, "estimates.csv"))
#' compare_with_saved(
#'   new_folder = new_folder, saved_folder = saved_folder, tolerance = 1e-6,
#'   only_saved_rows = TRUE, verbose = FALSE
#' )$finding
#' #> [1] "same"
compare_with_saved <- function(new_folder, saved_folder, tolerance = 1e-6,
                               only_saved_rows = FALSE, verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(new_folder), dir.exists(new_folder),
                          msg = "new_folder must be a folder that exists.")
  assertthat::assert_that(assertthat::is.string(saved_folder), dir.exists(saved_folder),
                          msg = "saved_folder must be a folder that exists.")
  assertthat::assert_that(assertthat::is.number(tolerance), tolerance >= 0,
                          assertthat::is.flag(only_saved_rows),
                          assertthat::is.flag(verbose))
  tell_step(verbose, "Comparing ", new_folder, " with ", saved_folder)
  # A run record holds dates and versions, so it is never the same twice. The original
  # mirabegron folder also keeps the tables of its first look and trial, which a rerun
  # doesn't repeat.
  tables_in <- \(folder) {
    found <- list.files(folder, "[.]csv$")
    found[!found %in% c("run_record.csv", "source_counts.csv") &
            !endsWith(found, "_trial.csv")]
  }
  saved_tables <- tables_in(saved_folder)
  assertthat::assert_that(length(saved_tables) > 0,
                          msg = paste("No CSV table in", saved_folder))
  all_tables <- if (only_saved_rows) saved_tables else
    union(saved_tables, tables_in(new_folder))
  compared <- purrr::map(sort(all_tables), \(table_name) compare_one_table(
    table_name, new_folder, saved_folder, tolerance, only_saved_rows)) |>
    dplyr::bind_rows()
  purrr::pwalk(compared, \(table, values_compared, values_different, largest_difference,
                           finding) tell_step(verbose, finding, ": ", table, ", ",
    values_compared, " values", if (values_different %in% 0) "" else
      paste0(", ", values_different, " differ")))
  compared
}

#' @importFrom readr cols read_csv
#' @noRd
read_as_text <- function(table_path) {
  readr::read_csv(table_path, col_types = readr::cols(.default = "c"), na = c("", "NA"),
                  show_col_types = FALSE, progress = FALSE)
}

#' @importFrom tibble tibble
#' @noRd
compare_one_table <- function(table_name, new_folder, saved_folder, tolerance,
                              only_saved_rows) {
  describe <- \(finding, compared = 0, different = NA, largest = NA) tibble::tibble(
    table = table_name, values_compared = as.integer(compared),
    values_different = as.integer(different), largest_difference = as.numeric(largest),
    finding = finding)
  if (!file.exists(file.path(new_folder, table_name))) return(describe("missing"))
  if (!file.exists(file.path(saved_folder, table_name))) return(describe("new"))
  new_rows <- read_as_text(file.path(new_folder, table_name))
  saved_rows <- read_as_text(file.path(saved_folder, table_name))
  # The choices fingerprint names the run and not a result.
  shared <- setdiff(names(saved_rows), "choices_fingerprint")
  same_shape <- all(shared %in% names(new_rows)) &&
    (only_saved_rows || nrow(new_rows) == nrow(saved_rows))
  if (!same_shape) return(describe("different"))
  if (only_saved_rows) {
    labels <- intersect(c("question", "analysis"), shared)
    if (length(labels) == 0) return(describe("different"))
    label_rows <- \(rows) do.call(paste, c(unname(as.list(rows[labels])), sep = " | "))
    new_rows <- new_rows[match(label_rows(saved_rows), label_rows(new_rows)), ]
  }
  new_values <- unlist(new_rows[shared], use.names = FALSE)
  saved_values <- unlist(saved_rows[shared], use.names = FALSE)
  as_number <- \(values) suppressWarnings(as.numeric(values))
  apart <- abs(as_number(new_values) - as_number(saved_values))
  allowed <- tolerance * pmax(1, abs(as_number(saved_values)))
  same_text <- (is.na(new_values) & is.na(saved_values)) |
    (!is.na(new_values) & !is.na(saved_values) & new_values == saved_values)
  same_value <- same_text | (!is.na(apart) & apart <= allowed)
  describe(if (all(same_value)) "same" else "different", length(same_value),
           sum(!same_value), if (all(is.na(apart))) NA else max(apart, na.rm = TRUE))
}
