#' The planned secondary analyses and the exploratory ones of Addendum 1
#'
#' Runs what Addendum 1 of December 26, 2026 lists: Table 1, the numbers for
#' Figure 1, the planned secondary analyses, and eight exploratory analyses that
#' were added after the main result was seen. It first repeats the main analysis
#' and stops unless the answer matches the locked one, so nothing here can
#' replace or change the main result. Every answer is an association.
#'
#' The source databases are opened read-only. Only group totals are printed and
#' written, and groups of 1 to 10 doctors are hidden.
#'
#' @param step Character. "trial" puts random OBGYNs through every added analysis
#'   with two bootstrap samples and shows no result. "full" runs the stop checks,
#'   the lock on the main result and then every added analysis.
#' @param reference_path Character. CSV with columns npi, subspecialty, gender
#'   and vesicare_2019_files, as in run_myrbetriq_study().
#' @param link_paths Character. The same profile ID link files, in the same
#'   order, as the main run. Use character() for none.
#' @param payment_class_path Character. The drug list.
#' @param locked_path Character. The main run's estimates.csv. Its "Main
#'   analysis" row is the lock. Used only by the full step.
#' @param table_folder Character. Folder for the new tables. Keep it apart from
#'   the main run's folder.
#' @param settings List from study_settings(). Leave it alone for the real study.
#' @param smallest_subgroup Number. With fewer paid or comparison doctors than
#'   this, only the count is reported. Addendum 1 fixes it at 50.
#' @param trial_doctors Number. Random OBGYNs in the trial. The main run's 100
#'   would hold only about three newly paid doctors, too few to try the models.
#' @param database_paths Named character with "payments" and "partd", or NULL to
#'   find both files on the external drive.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list of tables of group totals: table_1, estimates,
#'   drift_bounds, relative and payment_years. After "trial", only checks.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom dplyr across mutate
#' @importFrom purrr map
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Try every added analysis on 5,000 random OBGYNs. No result is shown.
#' run_added_analyses(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_added",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' #> [myrbetriq_study] Trial passed. Every added analysis ran. No result is shown.
#'
#' # 2. The full run, with the main run's two link files in the same order.
#' added <- run_added_analyses(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_added",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' added$drift_bounds
#' #> One row for each size of drift, with its interval.
#'
#' # 3. The full run, naming both database files and logging nothing.
#' added <- run_added_analyses(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_added",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' added$table_1
#' #> One row for each characteristic, before and after adjustment.
#' }
run_added_analyses <- function(step = "trial",
                               reference_path = "inputs/obgyn_reference_list.csv",
                               link_paths = character(),
                               payment_class_path = "inputs/Payment_Class.csv",
                               locked_path = "tables/estimates.csv",
                               table_folder = "tables_added",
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
  assertthat::assert_that(assertthat::is.string(locked_path),
                          step == "trial" || file.exists(locked_path))
  assertthat::assert_that(assertthat::is.string(table_folder), is.list(settings))
  assertthat::assert_that(assertthat::is.count(smallest_subgroup),
                          assertthat::is.count(trial_doctors))
  assertthat::assert_that(is.function(open_connection), assertthat::is.flag(verbose))
  trial <- step == "trial"
  log_step(verbose, "Addendum 1, step: ", step, ". Link files: ", length(link_paths),
           ". Lock: ", locked_path, ". Tables: ", table_folder)
  if (is.null(database_paths)) database_paths <- find_study_databases(verbose)
  save_table <- \(group_totals, table_name)
    write_table(group_totals, table_name, table_folder, verbose)
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  sources <- describe_sources(connection, settings, verbose)
  records <- load_study_records(connection, sources, reference_path, link_paths,
                                payment_class_path, settings,
                                if (trial) trial_doctors, verbose)
  checks <- run_stop_checks(records, settings, verbose, trial)
  stop_if_failed(checks)
  records <- load_added_records(connection, records, verbose)
  if (trial) {
    settings$bootstrap_samples <- 2
    smallest_subgroup <- 2
  }
  main_stack <- stack_comparisons(records, yearly_comparisons(settings$payment_years),
                                  settings)
  if (!trial) {
    confirm_main_result(tibble::tibble(
      paid_doctors = dplyr::n_distinct(main_stack$npi[main_stack$paid]),
      comparison_doctors = dplyr::n_distinct(main_stack$npi[!main_stack$paid]),
      difference = adjusted_difference(main_stack, rep(1, nrow(main_stack)))),
      locked_path)
    log_step(verbose, "The main result matches the locked one")
  }
  missing_early <- hide_small_counts(count_missing_early(records, settings),
                                     c("doctors", "no_early_row"))
  log_table(verbose, "Doctors with no Part D row in 2013 or 2014", missing_early)
  if (!trial) save_table(missing_early, "missing_early")
  table_1 <- hide_table_1(build_table_1(main_stack, records, settings))
  if (!trial) save_table(table_1, "table_1")
  estimates <- estimate_added_analyses(
    list_added_analyses(records, settings), settings, smallest_subgroup,
    if (trial) \(rows) NULL else \(rows) save_table(rows, "added_estimates"),
    verbose && !trial)
  log_step(verbose, "Joint estimates: drift bounds, relative size, payment years")
  drift_stacks <- list(
    main = main_stack,
    last_drift = stack_comparisons(
      records, yearly_comparisons(settings$payment_years, -2, -1), settings),
    first_drift = stack_comparisons(
      records, yearly_comparisons(settings$payment_years[-1], -3, -2), settings))
  drift_bounds <- bound_drift(estimate_together(drift_stacks, settings),
                              c(0.5, 1, 1.5, 2))
  relative <- relative_size(main_stack, settings)
  payment_years <- purrr::map(year_groups(), \(years_kept)
    main_stack[main_stack$comparison_id %in% years_kept, ]) |>
    purrr::keep(\(stacked) sum(stacked$paid) >= smallest_subgroup) |>
    average_payment_years(settings)
  if (trial) {
    log_step(verbose, "Trial passed. Every added analysis ran. No result is shown.")
    return(invisible(list(checks = checks)))
  }
  save_table(drift_bounds, "drift_bounds")
  save_table(relative, "relative_size")
  save_table(payment_years, "payment_year_average")
  log_table(verbose, "Added estimates, as shares",
            hide_small_counts(estimates, c("paid_doctors", "comparison_doctors")))
  log_table(verbose, "Drift bounds", drift_bounds)
  log_step(verbose, "Added analyses finished. The main result is unchanged.")
  invisible(list(checks = checks, table_1 = table_1, estimates = estimates,
                 drift_bounds = drift_bounds, relative = relative,
                 payment_years = payment_years))
}

#' @noRd
find_study_databases <- function(verbose, with_later_files = FALSE) {
  # The 2023 and 2024 Part D files, for Gemtesa only, are optional.
  later_path <- if (with_later_files) Sys.getenv("MYRBETRIQ_PARTD_LATER_DUCKDB") else ""
  if (nzchar(later_path) && !file.exists(later_path)) {
    stop("No database at MYRBETRIQ_PARTD_LATER_DUCKDB: ", later_path)
  }
  c(payments = resolve_duckdb("open_payments_data/open_payments_merged_2013_2024.duckdb",
                              "MufflySamsung*", env_var = "MYRBETRIQ_PAYMENTS_DUCKDB",
                              quiet = !verbose),
    partd = resolve_duckdb("medicare_partd.duckdb", "MufflySamsung*",
                           env_var = "MYRBETRIQ_PARTD_DUCKDB", quiet = !verbose),
    if (nzchar(later_path)) c(partd_later = later_path))
}

# A Table 1 share that stands for 1 to 10 doctors is hidden, with its difference.
#' @importFrom dplyr mutate select
#' @noRd
hide_table_1 <- function(table_1) {
  too_few <- \(count) !is.na(count) & count >= 1 & count <= 10
  hidden <- too_few(table_1$paid_count) | too_few(table_1$comparison_count)
  shown <- c("paid", "comparison", "comparison_adjusted", "difference_before",
             "difference_after")
  table_1[hidden, shown] <- NA_real_
  dplyr::select(table_1, -"paid_count", -"comparison_count")
}
