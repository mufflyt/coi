#' The update with the 2023 and 2024 files
#'
#' Runs the five parts that Addendum 5 of December 28, 2026 sets out: the main
#' analysis with first payments through 2023 and prescribing through 2024, the new
#' payment years alone, the longer look at the earlier trend, the figure by year, and
#' the comparison with later-paid doctors. It is a labeled update and never replaces
#' the main result. It stops unless the main result is first repeated from the 2013 to
#' 2022 files, and unless first payments in 2015 to 2021 give the same answer again
#' with the new files loaded. Every answer is an association.
#'
#' The source databases are opened read-only. Only group totals are printed and
#' written, and groups of 1 to 10 doctors are hidden.
#'
#' @param step Character. "trial" puts random OBGYNs through every analysis with
#'   two bootstrap samples and shows no result. "full" runs the stop checks, both
#'   locks and then everything.
#' @param reference_path Character. CSV with columns npi, subspecialty, gender
#'   and vesicare_2019_files, as in run_myrbetriq_study().
#' @param link_paths Character. The same profile ID link files, in the same
#'   order, as the main run. Use character() for none.
#' @param payment_class_path Character. The bladder drug list of the main run.
#' @param other_drugs_path Character. The drug list of Addendum 4. Its loading step
#'   is reused, and no other drug is analyzed here.
#' @param locked_path Character. The main run's estimates.csv. Its "Main
#'   analysis" row is the lock. Used only by the full step.
#' @param table_folder Character. Folder for the new tables. Keep it apart from
#'   the folders of the earlier runs.
#' @param settings List from study_settings(). Leave it alone for the real study.
#'   The update's own last years are set inside.
#' @param smallest_subgroup Number. No estimate is given with fewer doctors on
#'   either side. Addendum 5 fixes it at 50.
#' @param trial_doctors Number. Random OBGYNs in the trial.
#' @param database_paths Named character with "payments", "partd" and
#'   "partd_later". NULL finds the first two on the external drive and the third
#'   from MYRBETRIQ_PARTD_LATER_DUCKDB.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list of tables of group totals: estimates, long_trend,
#'   long_bounds, long_summary, by_year and reading. After "trial", only checks.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom DBI dbDisconnect
#' @importFrom dplyr n_distinct
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Try everything on 5,000 random OBGYNs. No result is shown.
#' run_fifth_addendum(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   other_drugs_path = "inputs/other_drugs.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_fifth",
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
#' fifth <- run_fifth_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   other_drugs_path = "inputs/other_drugs.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_fifth",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' fifth$reading
#' #> One row for each reading rule of Addendum 5, applied.
#'
#' # 3. The full run, naming all three database files and logging nothing.
#' fifth <- run_fifth_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   other_drugs_path = "inputs/other_drugs.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_fifth",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb",
#'                      partd_later = "medicare_partd_2023_2024.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' fifth$estimates
#' #> Two rows, the difference and its earlier trend, for Parts 1, 2 and 5.
#' }
run_fifth_addendum <- function(step = "trial",
                               reference_path = "inputs/obgyn_reference_list.csv",
                               link_paths = character(),
                               payment_class_path = "inputs/Payment_Class.csv",
                               other_drugs_path = "inputs/other_drugs.csv",
                               locked_path = "tables/estimates.csv",
                               table_folder = "tables_fifth",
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
  log_step(verbose, "Addendum 5, step: ", step, ". Link files: ", length(link_paths),
           ". Lock: ", locked_path, ". Tables: ", table_folder)
  if (is.null(database_paths)) {
    database_paths <- find_study_databases(verbose, with_later_files = TRUE)
  }
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  later_tables <- describe_later_partd(connection, verbose)
  if (!setequal(later_tables$service_year, 2023:2024)) {
    stop("Addendum 5 needs the 2023 and the 2024 Part D files. Nothing was run.")
  }
  prepared <- prepare_added_run(connection, reference_path, link_paths,
                                payment_class_path, locked_path, settings, trial,
                                trial_doctors, verbose)
  main_groups <- count_main_groups(prepared$main_stack, prepared$records, settings)
  old_long_groups <- count_long_groups(prepared$records, settings)

  log_step(verbose, "Loading 2013 to 2024 and checking the second lock")
  sources <- describe_sources(connection, settings, FALSE)
  later_records <- load_other_records(connection, sources, later_tables,
                                      other_drugs_path, payment_class_path,
                                      prepared$records$reference_doctors, verbose)
  assertthat::assert_that(setequal(later_records$partd_years, 2013:2024),
                          msg = "Prescribing and payments must both cover 2013 to 2024")
  confirm_second_lock(later_records, prepared$main_stack, settings)
  log_step(verbose, "First payments in 2015 to 2021 give the main analysis again")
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

  log_step(verbose, "Parts 1, 2 and 5. All years, the new years and later-paid doctors")
  estimates <- estimate_update(later_records, settings, smallest_subgroup, FALSE)
  keep(hide_update(estimates, main_groups), "update_estimates")

  log_step(verbose, "Part 3. The earlier trend with three earlier steps")
  long_trend <- estimate_long_trend(later_records, settings, smallest_subgroup,
                                    long_update_years())
  later_paid <- estimate_later_paid(later_records, settings, smallest_subgroup,
                                    long_update_years())
  keep(long_trend$points, "update_long_trend")
  keep(long_trend$bounds, "update_long_trend_bounds")
  keep(summarise_long_update(long_trend, later_paid, old_long_groups),
       "update_long_trend_summary")

  log_step(verbose, "Part 4. Year by year, with and without the earlier trend")
  keep(estimate_trend_removed(later_records, settings, smallest_subgroup,
                              update_versions(), last_year = 2024), "update_by_year")

  keep(read_addendum_5(estimates, long_trend, settings), "fifth_reading")
  if (trial) {
    log_step(verbose, "Trial passed. Everything ran. No result is shown.")
    return(invisible(list(checks = prepared$checks)))
  }
  log_step(verbose, "Addendum 5 finished. The main result is unchanged.")
  invisible(c(prepared["checks"], list(
    estimates = shown$update_estimates, long_trend = shown$update_long_trend,
    long_bounds = shown$update_long_trend_bounds,
    long_summary = shown$update_long_trend_summary, by_year = shown$update_by_year,
    reading = shown$fifth_reading)))
}
