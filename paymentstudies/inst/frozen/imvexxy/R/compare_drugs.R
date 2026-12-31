#' Compare the main results of several drugs
#'
#' Puts the finished studies of several drugs side by side and corrects their p
#' values for the number of drugs with Holm's method, as the mirabegron plan does for
#' its other drugs. The reading rules are then applied with the corrected p value.
#'
#' Count every drug that was tried, also those without an estimate. Leaving one out
#' because its answer was dull makes the others look stronger than they are.
#'
#' @param table_folders Named character. The table folder of each finished study,
#'   named after its drug.
#' @param n_drugs_tried Number or NULL. How many drugs were tried in all. NULL counts
#'   the drugs in tried_path, or the folders when there is no such file.
#' @param smallest_paid_group Number. Fewer newly paid doctors make a pilot estimate.
#' @param comparison_path Character or NULL. Where to save the table. NULL saves
#'   nothing.
#' @param tried_path Character. The list of every drug tried, one row each.
#' @param verbose Logical. TRUE logs the inputs, the table and the file's path.
#'
#' @return A tibble with one row for each drug: paid_doctors, difference, low, high,
#'   trend, trend_low, trend_high, p_value, p_holm and reading.
#'
#' @importFrom assertthat assert_that is.count is.flag
#' @importFrom purrr imap list_rbind map_chr
#' @importFrom readr read_csv write_csv
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Two finished studies.
#' compare_drugs(
#'   table_folders = c(Vesicare = "studies/vesicare/tables",
#'                     Gemtesa = "studies/gemtesa/tables"),
#'   n_drugs_tried = NULL,
#'   smallest_paid_group = 200,
#'   comparison_path = "studies/two_drugs.csv",
#'   tried_path = "protocol/drugs_tried.csv",
#'   verbose = TRUE
#' )
#' #> One row for each drug, with p values corrected for every drug on the list.
#'
#' # 2. The same two, when a third drug was tried and couldn't be estimated.
#' compare_drugs(
#'   table_folders = c(Vesicare = "studies/vesicare/tables",
#'                     Gemtesa = "studies/gemtesa/tables"),
#'   n_drugs_tried = 3,
#'   smallest_paid_group = 200,
#'   comparison_path = NULL,
#'   tried_path = "protocol/drugs_tried.csv",
#'   verbose = FALSE
#' )
#' #> The same rows, with p values corrected for three.
#'
#' # 3. One study alone. Nothing is corrected.
#' compare_drugs(
#'   table_folders = c(Vesicare = "studies/vesicare/tables"),
#'   n_drugs_tried = 1,
#'   smallest_paid_group = 200,
#'   comparison_path = NULL,
#'   tried_path = "protocol/drugs_tried.csv",
#'   verbose = TRUE
#' )
#' }
compare_drugs <- function(table_folders, n_drugs_tried = NULL, smallest_paid_group = 200,
                          comparison_path = NULL,
                          tried_path = "protocol/drugs_tried.csv", verbose = TRUE) {
  if (is.null(n_drugs_tried)) n_drugs_tried <- if (file.exists(tried_path))
    nrow(read_drugs_tried(tried_path)) else length(table_folders)
  assertthat::assert_that(is.character(table_folders), length(table_folders) > 0,
    !is.null(names(table_folders)), !anyDuplicated(names(table_folders)),
    msg = "Name each table folder after its drug, once")
  assertthat::assert_that(assertthat::is.count(n_drugs_tried),
    n_drugs_tried >= length(table_folders),
    msg = "n_drugs_tried can't be smaller than the number of folders")
  assertthat::assert_that(assertthat::is.count(smallest_paid_group),
                          assertthat::is.flag(verbose))
  estimate_paths <- file.path(table_folders, "estimates.csv")
  assertthat::assert_that(all(file.exists(estimate_paths)), msg = paste(
    "No finished study in", paste(table_folders[!file.exists(estimate_paths)],
                                  collapse = ", ")))
  log_step(verbose, "Comparing ", show_names(names(table_folders)), ". Drugs tried: ",
           n_drugs_tried)
  compared <- purrr::imap(stats::setNames(estimate_paths, names(table_folders)),
                          read_one_study) |> purrr::list_rbind()
  compared$p_holm <- holm_correct(compared$p_value, n_drugs_tried)
  compared$reading <- purrr::map_chr(seq_len(nrow(compared)), \(row_number)
    read_drug(compared[row_number, ], smallest_paid_group))
  compared$too_few <- NULL
  log_table(verbose, "The drugs side by side", compared)
  if (!is.null(comparison_path)) {
    write_table(compared, sub("[.]csv$", "", basename(comparison_path)),
                dirname(comparison_path), verbose)
  }
  compared
}

#' @noRd
read_one_study <- function(estimate_path, drug_name) {
  estimates <- readr::read_csv(estimate_path, show_col_types = FALSE)
  main <- estimates[estimates$analysis == "Main analysis", ]
  earlier <- estimates[estimates$analysis == "Earlier trend", ]
  tibble::tibble(
    drug = drug_name, paid_doctors = as.character(main$paid_doctors),
    comparison_doctors = as.character(main$comparison_doctors),
    difference = main$difference, low = main$low, high = main$high,
    trend = earlier$difference, trend_low = earlier$low, trend_high = earlier$high,
    p_value = main$p_value, too_few = dplyr::coalesce(as.character(main$note), ""))
}

# Holm's correction for a fixed number of tests, even when some have no p value.
#' @noRd
holm_correct <- function(p_values, n_tests) {
  corrected <- rep(NA_real_, length(p_values))
  known <- !is.na(p_values)
  corrected[known] <- stats::p.adjust(p_values[known], "holm", n = n_tests)
  corrected
}

# The plan's reading rules, with the corrected p value in place of the interval.
#' @noRd
read_drug <- function(drug_row, smallest_paid_group) {
  main <- dplyr::mutate(drug_row, note = .data$too_few,
                        paid_doctors = suppressWarnings(as.numeric(.data$paid_doctors)))
  trend <- data.frame(difference = drug_row$trend, low = drug_row$trend_low,
                      high = drug_row$trend_high)
  reading <- read_result(main, trend, smallest_paid_group)
  if (!startsWith(reading, "A first payment") || drug_row$p_holm < 0.05) return(reading)
  paste0("No clear difference once the number of drugs is counted: ",
         sub("^A first payment was followed by a difference of (.*)[.] This is an.*$",
             "\\1", reading), ".")
}
