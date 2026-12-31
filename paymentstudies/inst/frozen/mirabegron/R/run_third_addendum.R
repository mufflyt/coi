#' The dose-response analyses of Addendum 3
#'
#' Asks whether more Myrbetriq prescribing follows more Myrbetriq dollars, as
#' Addendum 3 of December 26, 2026 sets out: among newly paid OBGYNs with no
#' visible Myrbetriq in the two years before, then among all of them adjusted for
#' earlier claims. It first repeats the main analysis and stops unless the answer
#' matches the locked one, so nothing here can replace or change the main result.
#' Every answer is an association.
#'
#' The source databases are opened read-only. Only group totals are printed and
#' written, and groups of 1 to 10 doctors are hidden.
#'
#' @param step Character. "trial" puts random OBGYNs through every analysis with
#'   two bootstrap samples and shows no result. "full" runs the stop checks, the
#'   lock on the main result and then everything.
#' @param reference_path Character. CSV with columns npi, subspecialty, gender
#'   and vesicare_2019_files, as in run_myrbetriq_study().
#' @param link_paths Character. The same profile ID link files, in the same
#'   order, as the main run. Use character() for none.
#' @param payment_class_path Character. The drug list.
#' @param bands_path Character. The dollar bands, copied from categories.csv of
#'   Docs for Dollars, with columns category, description, start and end.
#' @param locked_path Character. The main run's estimates.csv. Its "Main
#'   analysis" row is the lock. Used only by the full step.
#' @param table_folder Character. Folder for the new tables. Keep it apart from
#'   the folders of the earlier runs.
#' @param settings List from study_settings(). Leave it alone for the real study.
#' @param smallest_subgroup Number. A band with fewer doctors is joined to the one
#'   below it. Addendum 3 fixes it at 50.
#' @param trial_doctors Number. Random OBGYNs in the trial.
#' @param database_paths Named character with "payments" and "partd", or NULL to
#'   find both files on the external drive.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list of tables of group totals: slopes, bands, unpaid and
#'   reading. After "trial", only checks.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom DBI dbDisconnect
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Try everything on 5,000 random OBGYNs. No result is shown.
#' run_third_addendum(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   bands_path = "inputs/dollar_bands.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_third",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' #> [myrbetriq_study] Trial passed. Everything ran. No result is shown.
#'
#' # 2. The full run, with the main run's two link files in the same order.
#' dose <- run_third_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   bands_path = "inputs/dollar_bands.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_third",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' dose$reading
#' #> Six rows: the four conditions, the widest limits and the answer.
#'
#' # 3. The full run, naming both database files and logging nothing.
#' dose <- run_third_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   bands_path = "inputs/dollar_bands.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_third",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' dose$bands
#' #> One row for each band of dollars or payments, in each group.
#' }
run_third_addendum <- function(step = "trial",
                               reference_path = "inputs/obgyn_reference_list.csv",
                               link_paths = character(),
                               payment_class_path = "inputs/Payment_Class.csv",
                               bands_path = "inputs/dollar_bands.csv",
                               locked_path = "tables/estimates.csv",
                               table_folder = "tables_third",
                               settings = study_settings(),
                               smallest_subgroup = 50,
                               trial_doctors = 5000,
                               database_paths = NULL,
                               open_connection = open_databases,
                               verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(step), step %in% c("trial", "full"))
  assertthat::assert_that(assertthat::is.string(reference_path),
                          file.exists(reference_path))
  assertthat::assert_that(is.character(link_paths), all(file.exists(link_paths)))
  assertthat::assert_that(assertthat::is.string(payment_class_path),
                          file.exists(payment_class_path))
  assertthat::assert_that(assertthat::is.string(bands_path), file.exists(bands_path))
  assertthat::assert_that(assertthat::is.string(locked_path),
                          step == "trial" || file.exists(locked_path))
  assertthat::assert_that(assertthat::is.string(table_folder), is.list(settings))
  assertthat::assert_that(assertthat::is.count(smallest_subgroup),
                          assertthat::is.count(trial_doctors))
  assertthat::assert_that(is.function(open_connection), assertthat::is.flag(verbose))
  trial <- step == "trial"
  log_step(verbose, "Addendum 3, step: ", step, ". Link files: ", length(link_paths),
           ". Lock: ", locked_path, ". Tables: ", table_folder)
  if (is.null(database_paths)) database_paths <- find_study_databases(verbose)
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  prepared <- prepare_added_run(connection, reference_path, link_paths,
                                payment_class_path, locked_path, settings, trial,
                                trial_doctors, verbose)
  if (trial) {
    settings$bootstrap_samples <- 2
    smallest_subgroup <- 2
  }
  dose <- estimate_dose_response(prepared, bands_path, settings, smallest_subgroup,
                                 verbose)
  dose$reading <- read_dose_answer(dose$slopes, dose$bands)
  if (trial) {
    log_step(verbose, "Trial passed. Everything ran. No result is shown.")
    return(invisible(list(checks = prepared$checks)))
  }
  shown <- list(
    dose_slopes = hide_dose_counts(dose$slopes),
    dose_bands = hide_dose_bands(dose$bands),
    dose_against_unpaid = hide_small_counts(dose$unpaid, c("paid_doctors",
                                                           "comparison_doctors")),
    dose_reading = dose$reading)
  for (table_name in names(shown)) {
    write_table(shown[[table_name]], table_name, table_folder, verbose)
    log_table(verbose, table_name, shown[[table_name]])
  }
  log_step(verbose, "Addendum 3 finished. The main result is unchanged.")
  invisible(c(prepared["checks"], stats::setNames(shown, c("slopes", "bands", "unpaid",
                                                         "reading"))))
}
