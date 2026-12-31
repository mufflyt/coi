#' The three exploratory analyses of Addendum 2
#'
#' Runs what Addendum 2 of December 26, 2026 lists, all of it defined after the
#' main result and Addendum 1 were seen: (1) the main analysis adjusted for, and
#' then limited to, earlier contact with industry; (2) doctors first paid early
#' in a calendar year against those first paid late in it; (3) Figure 1 with the
#' earlier trend taken out. It first repeats the main analysis and stops unless
#' the answer matches the locked one, so nothing here can replace or change the
#' main result. Every answer is an association.
#'
#' The source databases are opened read-only. Only group totals are printed and
#' written, and groups of 1 to 10 doctors are hidden.
#'
#' @param step Character. "trial" puts random OBGYNs through all three with two
#'   bootstrap samples and shows no result. "full" runs the stop checks, the lock
#'   on the main result and then all three.
#' @param reference_path Character. CSV with columns npi, subspecialty, gender
#'   and vesicare_2019_files, as in run_myrbetriq_study().
#' @param link_paths Character. The same profile ID link files, in the same
#'   order, as the main run. Use character() for none.
#' @param payment_class_path Character. The drug list.
#' @param locked_path Character. The main run's estimates.csv. Its "Main
#'   analysis" row is the lock. Used only by the full step.
#' @param table_folder Character. Folder for the new tables. Keep it apart from
#'   the folders of the earlier runs.
#' @param settings List from study_settings(). Leave it alone for the real study.
#' @param smallest_subgroup Number. With fewer doctors than this on either side,
#'   only the count is reported. Addendum 2 fixes it at 50.
#' @param trial_doctors Number. Random OBGYNs in the trial.
#' @param database_paths Named character with "payments" and "partd", or NULL to
#'   find both files on the external drive.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list of tables of group totals: contact, balance,
#'   drift_bounds, timing and trend_removed. After "trial", only checks.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom DBI dbDisconnect
#' @importFrom dplyr mutate n_distinct rename_with select
#' @importFrom purrr imap list_rbind map_lgl
#' @importFrom stringr str_replace
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Try all three on 5,000 random OBGYNs. No result is shown.
#' run_second_addendum(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_second",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' #> [myrbetriq_study] Trial passed. All three ran. No result is shown.
#'
#' # 2. The full run, with the main run's two link files in the same order.
#' second <- run_second_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_second",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' second$contact
#' #> Four rows: adjusted and limited, each with its earlier trend.
#'
#' # 3. The full run, naming both database files and logging nothing.
#' second <- run_second_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_second",
#'   settings = study_settings(),
#'   smallest_subgroup = 50,
#'   trial_doctors = 5000,
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' second$trend_removed
#' #> Seven rows for each version, with and without the earlier trend.
#' }
run_second_addendum <- function(step = "trial",
                                reference_path = "inputs/obgyn_reference_list.csv",
                                link_paths = character(),
                                payment_class_path = "inputs/Payment_Class.csv",
                                locked_path = "tables/estimates.csv",
                                table_folder = "tables_second",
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
  log_step(verbose, "Addendum 2, step: ", step, ". Link files: ", length(link_paths),
           ". Lock: ", locked_path, ". Tables: ", table_folder)
  if (is.null(database_paths)) database_paths <- find_study_databases(verbose)
  save_table <- \(group_totals, table_name) if (!trial)
    write_table(group_totals, table_name, table_folder, verbose)
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  sources <- describe_sources(connection, settings, verbose)
  records <- load_study_records(connection, sources, reference_path, link_paths,
                                payment_class_path, settings,
                                if (trial) trial_doctors, verbose)
  checks <- run_stop_checks(records, settings, verbose, trial)
  stop_if_failed(checks)
  records$contact_years <- load_contact_years(connection, verbose)
  if (trial) {
    settings$bootstrap_samples <- 2
    smallest_subgroup <- 2
  } else {
    main_stack <- stack_comparisons(records, yearly_comparisons(settings$payment_years),
                                    settings)
    confirm_main_result(tibble::tibble(
      paid_doctors = dplyr::n_distinct(main_stack$npi[main_stack$paid]),
      comparison_doctors = dplyr::n_distinct(main_stack$npi[!main_stack$paid]),
      difference = adjusted_difference(main_stack, rep(1, nrow(main_stack)))),
      locked_path)
    log_step(verbose, "The main result matches the locked one")
  }

  log_step(verbose, "1. Earlier contact with industry")
  contact_stacks <- stack_contact(records, settings)
  balance <- hide_contact_balance(balance_contact(contact_stacks[["1a Adjusted"]]$main))
  save_table(balance, "contact_balance")
  contact <- purrr::imap(contact_stacks, \(stacks, version) purrr::imap(
    stacks[c("main", "last_drift")], \(stacked, part) estimate_if_enough(
      stacked, paste0(version, ": ", if (part == "main") "main" else "earlier trend"),
      settings, verbose && !trial, smallest_subgroup)) |> purrr::list_rbind()) |>
    purrr::list_rbind() |>
    hide_small_shares()
  save_table(hide_small_counts(contact, c("paid_doctors", "comparison_doctors")),
             "contact_estimates")
  drift_bounds <- purrr::imap(contact_stacks, \(stacks, version) {
    if (!all(purrr::map_lgl(stacks, has_enough_doctors, smallest_subgroup))) return(NULL)
    bound_drift(estimate_together(stacks, settings), c(0.5, 1, 1.5, 2)) |>
      dplyr::mutate(version = version, .before = 1)
  }) |> purrr::list_rbind()
  save_table(drift_bounds, "contact_drift_bounds")

  log_step(verbose, "2. First paid early or late in the same year")
  timing <- purrr::imap(list_timing(records, settings), \(build_stack, analysis)
    estimate_if_enough(build_stack(), analysis, settings, verbose && !trial,
                       smallest_subgroup)) |>
    purrr::list_rbind() |>
    hide_small_shares() |>
    dplyr::rename_with(\(column) column |> stringr::str_replace("^paid_", "early_") |>
                         stringr::str_replace("^comparison_", "late_"))
  save_table(hide_small_counts(timing, c("early_doctors", "late_doctors")),
             "timing_estimates")

  log_step(verbose, "3. Figure 1 with the earlier trend taken out")
  trend_removed <- estimate_trend_removed(records, settings, smallest_subgroup)
  save_table(trend_removed, "trend_removed")
  if (trial) {
    log_step(verbose, "Trial passed. All three ran. No result is shown.")
    return(invisible(list(checks = checks)))
  }
  log_table(verbose, "1. Balance of contact with industry", balance)
  log_table(verbose, "1. Estimates, as shares",
            hide_small_counts(contact, c("paid_doctors", "comparison_doctors")))
  log_table(verbose, "1. Drift bounds", drift_bounds)
  log_table(verbose, "2. Early against late, as shares",
            hide_small_counts(timing, c("early_doctors", "late_doctors")))
  log_table(verbose, "3. Figure 1, with and without the earlier trend", trend_removed)
  log_step(verbose, "Addendum 2 finished. The main result is unchanged.")
  invisible(list(checks = checks, contact = contact, balance = balance,
                 drift_bounds = drift_bounds, timing = timing,
                 trend_removed = trend_removed))
}

# A share that stands for 1 to 10 doctors is hidden, with its differences. The
# number of payments is a mean, not a share, so it stands for no count.
#' @importFrom dplyr select
#' @noRd
hide_contact_balance <- function(balance) {
  too_few <- \(count) count >= 1 & count <= 10
  hidden <- too_few(balance$paid_count) | too_few(balance$comparison_count)
  balance[hidden, setdiff(names(balance), c("characteristic", "paid_count",
                                            "comparison_count"))] <- NA_real_
  dplyr::select(balance, -"paid_count", -"comparison_count")
}

#' @importFrom dplyr n_distinct
#' @noRd
has_enough_doctors <- function(stacked, smallest_subgroup) {
  min(dplyr::n_distinct(stacked$npi[stacked$paid]),
      dplyr::n_distinct(stacked$npi[!stacked$paid])) >= smallest_subgroup
}
