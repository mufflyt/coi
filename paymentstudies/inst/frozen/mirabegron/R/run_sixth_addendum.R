#' One definition of an OBGYN in every year
#'
#' Runs Addendum 6 of December 28, 2026. The locked plan counts a doctor as an OBGYN
#' when Medicare's 2013 or 2014 file by drug says so, or when the doctor is on a 2022
#' list. This check leaves the list out and uses only Medicare's own specialty:
#' obstetrics, gynecology or gynecologic oncology. It gives the main analysis under
#' four versions of that rule. It is a labeled check and never replaces the main
#' result. It stops unless the main result is first repeated, and unless every OBGYN
#' it drops is on the 2022 list. Every answer is an association.
#'
#' The source databases are opened read-only. Only group totals are printed and
#' written, and groups of 1 to 10 doctors are hidden.
#'
#' @param step Character. "trial" puts random OBGYNs through every version with two
#'   bootstrap samples and shows no result. "full" runs the stop checks, the locks
#'   and then everything.
#' @param reference_path Character. CSV with columns npi, subspecialty, gender
#'   and vesicare_2019_files, as in run_myrbetriq_study(). It is still needed, to
#'   repeat the main result first.
#' @param link_paths Character. The same profile ID link files, in the same
#'   order, as the main run. Use character() for none.
#' @param payment_class_path Character. The bladder drug list of the main run.
#' @param other_drugs_path Character. The drug list of Addendum 4. Its loading step
#'   is reused, and no other drug is analyzed here.
#' @param locked_path Character. The main run's estimates.csv. Its "Main analysis"
#'   row is the lock, and its interval sets the reading rule.
#' @param table_folder Character. Folder for the new tables. Keep it apart from
#'   the folders of the earlier runs.
#' @param settings List from study_settings(). Leave it alone for the real study.
#' @param smallest_subgroup Number. No estimate is given with fewer doctors on
#'   either side. Addendum 6 fixes it at 50.
#' @param trial_doctors Number. Random OBGYNs in the trial.
#' @param database_paths Named character with "payments", "partd" and
#'   "partd_later". NULL finds the first two on the external drive and the third
#'   from MYRBETRIQ_PARTD_LATER_DUCKDB.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list of tables of group totals: origins, estimates and
#'   reading. After "trial", only checks.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom DBI dbDisconnect
#' @importFrom dplyr filter
#' @importFrom readr read_csv
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Try everything on 5,000 random OBGYNs. No result is shown.
#' run_sixth_addendum(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   other_drugs_path = "inputs/other_drugs.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_sixth",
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
#' sixth <- run_sixth_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   other_drugs_path = "inputs/other_drugs.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_sixth",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' sixth$reading
#' #> One row on the 2022 list, then the plan's reading rule for each version.
#'
#' # 3. The full run, naming all three database files and logging nothing.
#' sixth <- run_sixth_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   other_drugs_path = "inputs/other_drugs.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_sixth",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb",
#'                      partd_later = "medicare_partd_2023_2024.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' sixth$origins
#' #> How many doctors Medicare calls OBGYNs, and how many only the list does.
#' }
run_sixth_addendum <- function(step = "trial",
                               reference_path = "inputs/obgyn_reference_list.csv",
                               link_paths = character(),
                               payment_class_path = "inputs/Payment_Class.csv",
                               other_drugs_path = "inputs/other_drugs.csv",
                               locked_path = "tables/estimates.csv",
                               table_folder = "tables_sixth",
                               settings = study_settings(),
                               smallest_subgroup = 50,
                               trial_doctors = 5000,
                               database_paths = NULL,
                               open_connection = open_databases,
                               verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(step), step %in% c("trial", "full"))
  assertthat::assert_that(is.character(link_paths), all(file.exists(link_paths)))
  for (input_path in list(reference_path, payment_class_path, other_drugs_path)) {
    assertthat::assert_that(assertthat::is.string(input_path), file.exists(input_path))
  }
  assertthat::assert_that(assertthat::is.string(locked_path),
                          step == "trial" || file.exists(locked_path))
  assertthat::assert_that(assertthat::is.string(table_folder), is.list(settings))
  assertthat::assert_that(assertthat::is.count(smallest_subgroup),
                          assertthat::is.count(trial_doctors))
  assertthat::assert_that(is.function(open_connection), assertthat::is.flag(verbose))
  trial <- step == "trial"
  log_step(verbose, "Addendum 6, step: ", step, ". Link files: ", length(link_paths),
           ". Lock: ", locked_path, ". Tables: ", table_folder)
  if (is.null(database_paths)) {
    database_paths <- find_study_databases(verbose, with_later_files = TRUE)
  }
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  later_tables <- describe_later_partd(connection, verbose)
  if (!setequal(later_tables$service_year, 2023:2024)) {
    stop("Addendum 6 needs the 2023 and the 2024 Part D files. Nothing was run.")
  }
  prepared <- prepare_added_run(connection, reference_path, link_paths,
                                payment_class_path, locked_path, settings, trial,
                                trial_doctors, verbose)

  log_step(verbose, "Reading Medicare's own specialty for every doctor, 2013 to 2022")
  sources <- describe_sources(connection, settings, FALSE)
  labels <- label_medicare_obgyns(connection, sources$partd_tables, settings)
  confirm_labels(prepared$records, labels, trial)
  log_step(verbose, "Everyone left out is an OBGYN only by the 2022 list")

  log_step(verbose, "Loading 2013 to 2024 and checking the second lock")
  later_records <- load_other_records(connection, sources, later_tables,
                                      other_drugs_path, payment_class_path,
                                      prepared$records$reference_doctors, verbose)
  assertthat::assert_that(setequal(later_records$partd_years, 2013:2024),
                          msg = "Prescribing and payments must both cover 2013 to 2024")
  confirm_second_lock(later_records, prepared$main_stack, settings)
  if (trial) {
    settings$bootstrap_samples <- 2
    smallest_subgroup <- 2
  }
  log_step(verbose, "Estimating four versions, each with its earlier trend")
  origins <- count_origins(prepared$main_stack, labels)
  estimates <- estimate_definitions(prepared$records, later_records, labels, settings,
                                    smallest_subgroup, FALSE)
  updated <- update_settings(settings)
  update_stack <- stack_comparisons(later_records,
                                    yearly_comparisons(updated$payment_years), updated)
  shown <- hide_definitions(estimates, list(main = count_reported(prepared$main_stack),
                                            update = count_reported(update_stack)))
  if (trial) {
    log_step(verbose, "Trial passed. Everything ran. No result is shown.")
    return(invisible(list(checks = prepared$checks)))
  }
  locked <- readr::read_csv(locked_path, show_col_types = FALSE) |>
    dplyr::filter(.data$analysis == "Main analysis")
  sixth_tables <- list(
    definition_origins = origins, definition_estimates = shown,
    sixth_reading = read_addendum_6(estimates, list(low = as.numeric(locked$low),
                                                    high = as.numeric(locked$high)),
                                    settings))
  for (table_name in names(sixth_tables)) {
    write_table(sixth_tables[[table_name]], table_name, table_folder, verbose)
    log_table(verbose, table_name, sixth_tables[[table_name]])
  }
  log_step(verbose, "Addendum 6 finished. The main result is unchanged.")
  invisible(c(prepared["checks"], list(origins = origins, estimates = shown,
                                       reading = sixth_tables$sixth_reading)))
}
