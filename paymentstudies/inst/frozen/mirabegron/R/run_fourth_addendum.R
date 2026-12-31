#' The analyses of Addendum 4
#'
#' Runs the four parts that Addendum 4 of December 28, 2026 sets out: a longer look
#' at the earlier trend, the number of claims with hidden counts read as 0 and then
#' as 10, the other drugs of the plan, and the protocol's own comparison for 2014 to
#' 2017. It first repeats the main analysis and stops unless the answer matches the
#' locked one, so nothing here can replace or change the main result. Every answer
#' is an association.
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
#' @param payment_class_path Character. The bladder drug list of the main run.
#' @param other_drugs_path Character. The names of the other drugs, with columns
#'   drug, listed_name and payment_must_name.
#' @param protocol_classes_path Character. The old project's Payment_Class.csv,
#'   unchanged, with columns Class, Drug and DrugName.
#' @param districts_path Character. The old project's list of ACOG districts by
#'   state, unchanged.
#' @param locked_path Character. The main run's estimates.csv. Its "Main
#'   analysis" row is the lock. Used only by the full step.
#' @param table_folder Character. Folder for the new tables. Keep it apart from
#'   the folders of the earlier runs.
#' @param settings List from study_settings(). Leave it alone for the real study.
#' @param smallest_subgroup Number. No estimate is given with fewer doctors on
#'   either side. Addendum 4 fixes it at 50.
#' @param trial_doctors Number. Random OBGYNs in the trial.
#' @param database_paths Named character with "payments" and "partd", and
#'   "partd_later" when the 2023 and 2024 files are there. NULL finds the first two
#'   on the external drive and the third from MYRBETRIQ_PARTD_LATER_DUCKDB.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list of tables of group totals: long_trend, long_bounds,
#'   claims, other_drugs, protocol and reading. After "trial", only checks.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom DBI dbDisconnect
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Try everything on 5,000 random OBGYNs. No result is shown.
#' run_fourth_addendum(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   other_drugs_path = "inputs/other_drugs.csv",
#'   protocol_classes_path = "inputs/protocol_classes.csv",
#'   districts_path = "inputs/acog_districts.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_fourth",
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
#' fourth <- run_fourth_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   other_drugs_path = "inputs/other_drugs.csv",
#'   protocol_classes_path = "inputs/protocol_classes.csv",
#'   districts_path = "inputs/acog_districts.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_fourth",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' fourth$reading
#' #> One row for each reading rule of Addendum 4, applied.
#'
#' # 3. The full run, naming all three database files and logging nothing.
#' fourth <- run_fourth_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   other_drugs_path = "inputs/other_drugs.csv",
#'   protocol_classes_path = "inputs/protocol_classes.csv",
#'   districts_path = "inputs/acog_districts.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_fourth",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb",
#'                      partd_later = "medicare_partd_2023_2024.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' fourth$other_drugs
#' #> One row for each drug and check, with its earlier trend and Holm p value.
#' }
run_fourth_addendum <- function(step = "trial",
                                reference_path = "inputs/obgyn_reference_list.csv",
                                link_paths = character(),
                                payment_class_path = "inputs/Payment_Class.csv",
                                other_drugs_path = "inputs/other_drugs.csv",
                                protocol_classes_path = "inputs/protocol_classes.csv",
                                districts_path = "inputs/acog_districts.csv",
                                locked_path = "tables/estimates.csv",
                                table_folder = "tables_fourth",
                                settings = study_settings(),
                                smallest_subgroup = 50,
                                trial_doctors = 5000,
                                database_paths = NULL,
                                open_connection = open_databases,
                                verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(step), step %in% c("trial", "full"))
  assertthat::assert_that(is.character(link_paths), all(file.exists(link_paths)))
  for (input_path in list(reference_path, payment_class_path, other_drugs_path,
                          protocol_classes_path, districts_path)) {
    assertthat::assert_that(assertthat::is.string(input_path), file.exists(input_path))
  }
  assertthat::assert_that(assertthat::is.string(locked_path),
                          step == "trial" || file.exists(locked_path))
  assertthat::assert_that(assertthat::is.string(table_folder), is.list(settings))
  assertthat::assert_that(assertthat::is.count(smallest_subgroup),
                          assertthat::is.count(trial_doctors))
  assertthat::assert_that(is.function(open_connection), assertthat::is.flag(verbose))
  trial <- step == "trial"
  log_step(verbose, "Addendum 4, step: ", step, ". Link files: ", length(link_paths),
           ". Lock: ", locked_path, ". Tables: ", table_folder)
  if (is.null(database_paths)) {
    database_paths <- find_study_databases(verbose, with_later_files = TRUE)
  }
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  prepared <- prepare_added_run(connection, reference_path, link_paths,
                                payment_class_path, locked_path, settings, trial,
                                trial_doctors, verbose)
  records <- prepared$records
  if (trial) {
    settings$bootstrap_samples <- 2
    smallest_subgroup <- 2
  }
  shown <- list()
  keep <- \(group_totals, table_name) {
    shown[[table_name]] <<- group_totals
    if (trial) return(invisible(NULL))
    write_table(group_totals, table_name, table_folder, verbose)
    log_table(verbose, table_name, group_totals)
  }

  log_step(verbose, "1. The earlier trend with three earlier steps")
  long_trend <- estimate_long_trend(records, settings, smallest_subgroup)
  later_paid <- estimate_later_paid(records, settings, smallest_subgroup)
  keep(long_trend$points, "long_trend")
  keep(long_trend$bounds, "long_trend_bounds")
  keep(summarise_long_trend(long_trend, later_paid), "long_trend_summary")

  log_step(verbose, "2. The number of claims, hidden counts as 0 and as 10")
  claims <- estimate_claims(records, settings, smallest_subgroup, verbose && !trial)
  keep(dplyr::mutate(hide_small_counts(claims, c("paid_doctors", "comparison_doctors")),
                     crude_difference = NULL), "hidden_counts")

  log_step(verbose, "3. The other drugs")
  later_tables <- describe_later_partd(connection, verbose)
  sources <- describe_sources(connection, settings, FALSE)
  other_records <- load_other_records(connection, sources, later_tables,
                                      other_drugs_path, payment_class_path,
                                      records$reference_doctors, verbose)
  other_drugs <- estimate_other_drugs(other_records, settings, smallest_subgroup,
                                      other_records$partd_years, verbose && !trial)
  keep(hide_other_drugs(other_drugs), "other_drugs")

  log_step(verbose, "4. The protocol's own comparison, 2014 to 2017")
  protocol_records <- load_protocol_records(connection, protocol_classes_path,
                                            districts_path, other_records$doctor_traits,
                                            verbose)
  keep(hide_protocol_cells(estimate_protocol(protocol_records, smallest_subgroup)),
       "protocol_comparison")

  keep(read_addendum_4(long_trend, claims, other_drugs), "fourth_reading")
  if (trial) {
    log_step(verbose, "Trial passed. Everything ran. No result is shown.")
    return(invisible(list(checks = prepared$checks)))
  }
  log_step(verbose, "Addendum 4 finished. The main result is unchanged.")
  invisible(c(prepared["checks"], list(
    long_trend = shown$long_trend, long_bounds = shown$long_trend_bounds,
    long_summary = shown$long_trend_summary, claims = shown$hidden_counts,
    other_drugs = shown$other_drugs, protocol = shown$protocol_comparison,
    reading = shown$fourth_reading)))
}
