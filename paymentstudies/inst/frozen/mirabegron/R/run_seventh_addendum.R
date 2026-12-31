#' Describe who was paid, and with what
#'
#' Runs Addendum 7 of December 28, 2026, which only describes. It counts every payment
#' to the study's OBGYNs that names Myrbetriq, by year and by Open Payments' own type,
#' and it gives the odds of a first Myrbetriq payment by gender, subspecialty, ACOG
#' district and early prescribing. It estimates nothing about prescribing after a
#' payment, and it changes neither the main result nor its adjustment. It stops unless
#' the main result is first repeated.
#'
#' Gender that the 2022 list doesn't give is missing here, not a group. Doctors with a
#' missing trait are left out of the odds ratios that use it, and their number is given.
#'
#' The source databases are opened read-only. Only group totals are printed and
#' written, and groups of 1 to 10 doctors are hidden.
#'
#' @param step Character. "trial" puts random OBGYNs through every step with two
#'   bootstrap samples and shows no result. "full" runs the stop checks, the lock
#'   and then everything.
#' @param reference_path Character. CSV with columns npi, subspecialty, gender
#'   and vesicare_2019_files, as in run_myrbetriq_study().
#' @param link_paths Character. The same profile ID link files, in the same
#'   order, as the main run. Use character() for none.
#' @param payment_class_path Character. The bladder drug list of the main run.
#' @param districts_path Character. The old project's list of states and ACOG
#'   districts, unchanged.
#' @param locked_path Character. The main run's estimates.csv. Its "Main analysis"
#'   row is the lock.
#' @param table_folder Character. Folder for the new tables. Keep it apart from
#'   the folders of the earlier runs.
#' @param payment_type_years Whole numbers. Calendar years of payments to count.
#' @param settings List from study_settings(). Leave it alone for the real study.
#' @param trial_doctors Number. Random OBGYNs in the trial.
#' @param database_paths Named character with "payments" and "partd". NULL finds
#'   both on the external drive.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list of tables of group totals: characteristics, missing and
#'   payment_types. After "trial", only checks.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom DBI dbDisconnect
#' @importFrom dplyr filter transmute
#' @importFrom readr read_csv
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Try everything on 5,000 random OBGYNs. No result is shown.
#' run_seventh_addendum(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   districts_path = "inputs/acog_districts.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_seventh",
#'   payment_type_years = 2013:2024,
#'   settings = study_settings(),
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' #> [myrbetriq_study] Trial passed. Everything ran. No result is shown.
#'
#' # 2. The full run, with the main run's two link files in the same order.
#' seventh <- run_seventh_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   districts_path = "inputs/acog_districts.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_seventh",
#'   payment_type_years = 2013:2024,
#'   settings = study_settings(),
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' seventh$payment_types
#' #> One row for each year and type, with payments, dollars and doctors.
#'
#' # 3. Payments through 2022 only, naming both databases and logging nothing.
#' seventh <- run_seventh_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   districts_path = "inputs/acog_districts.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_seventh",
#'   payment_type_years = 2013:2022,
#'   settings = study_settings(),
#'   trial_doctors = 5000,
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' seventh$characteristics
#' #> One row for each level of each characteristic, with its odds ratio.
#' }
run_seventh_addendum <- function(step = "trial",
                                 reference_path = "inputs/obgyn_reference_list.csv",
                                 link_paths = character(),
                                 payment_class_path = "inputs/Payment_Class.csv",
                                 districts_path = "inputs/acog_districts.csv",
                                 locked_path = "tables/estimates.csv",
                                 table_folder = "tables_seventh",
                                 payment_type_years = 2013:2024,
                                 settings = study_settings(),
                                 trial_doctors = 5000,
                                 database_paths = NULL,
                                 open_connection = open_databases,
                                 verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(step), step %in% c("trial", "full"))
  assertthat::assert_that(is.character(link_paths), all(file.exists(link_paths)))
  for (input_path in list(reference_path, payment_class_path, districts_path)) {
    assertthat::assert_that(assertthat::is.string(input_path), file.exists(input_path))
  }
  assertthat::assert_that(assertthat::is.string(locked_path),
                          step == "trial" || file.exists(locked_path))
  assertthat::assert_that(assertthat::is.string(table_folder), is.list(settings))
  assertthat::assert_that(is.numeric(payment_type_years), length(payment_type_years) > 0)
  assertthat::assert_that(assertthat::is.count(trial_doctors))
  assertthat::assert_that(is.function(open_connection), assertthat::is.flag(verbose))
  trial <- step == "trial"
  log_step(verbose, "Addendum 7, step: ", step, ". Link files: ", length(link_paths),
           ". Lock: ", locked_path, ". Tables: ", table_folder)
  if (is.null(database_paths)) database_paths <- find_study_databases(verbose)
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  prepared <- prepare_added_run(connection, reference_path, link_paths,
                                payment_class_path, locked_path, settings, trial,
                                trial_doctors, verbose)
  if (trial) settings$bootstrap_samples <- 2

  log_step(verbose, "Describing who had a first Myrbetriq payment")
  districts <- readr::read_csv(districts_path, show_col_types = FALSE) |>
    dplyr::transmute(state = .data$State_Abbreviations,
                     district = .data$ACOG_District_of_medical_school)
  described <- describe_characteristics(prepared$records, prepared$main_stack, districts,
                                        settings)
  missing <- count_missing_traits(described)
  odds <- estimate_characteristics(described, settings)

  log_step(verbose, "Counting payments by type, ", min(payment_type_years), " to ",
           max(payment_type_years))
  sources <- describe_sources(connection, settings, FALSE)
  type_tables <- dplyr::filter(sources$payment_tables,
                               .data$program_year %in% payment_type_years)
  assertthat::assert_that(setequal(type_tables$program_year, payment_type_years),
                          msg = "A year of payments is missing. Nothing was written.")
  load_op(connection, type_tables)
  split_payments(connection)
  add_class(connection, payment_class_path)
  combine_payments(connection)
  doctor_types <- load_payment_types(connection)
  if (trial) {
    log_step(verbose, "Trial passed. Everything ran. No result is shown.")
    return(invisible(list(checks = prepared$checks)))
  }
  seventh_tables <- list(payment_characteristics = hide_characteristics(odds, missing),
                         missing_traits = hide_missing_traits(missing),
                         payment_types = hide_payment_types(doctor_types))
  for (table_name in names(seventh_tables)) {
    write_table(seventh_tables[[table_name]], table_name, table_folder, verbose)
    log_table(verbose, table_name, seventh_tables[[table_name]])
  }
  log_step(verbose, "Addendum 7 finished. The main result is unchanged.")
  invisible(c(prepared["checks"],
              list(characteristics = seventh_tables$payment_characteristics,
                   missing = seventh_tables$missing_traits,
                   payment_types = seventh_tables$payment_types)))
}
