#' Count the urologists a payment study could use
#'
#' A count and nothing else, set out on the study page on December 28, 2026. It applies
#' the locked plan's own definitions to urologists: how many had a bladder drug in 2013
#' or 2014, how many were already paid about Myrbetriq by the end of 2014, how many
#' were first paid later, and how many could serve as unpaid comparisons, by payment
#' year. It gives no result about prescribing, so that a later plan can still be
#' written before any is seen. It doesn't change the main result or the OBGYN paper.
#'
#' It first counts the OBGYNs of the main analysis the same way, and stops unless both
#' group sizes match the locked ones. The source databases are opened read-only. Only
#' group totals are printed and written, and groups of 1 to 10 doctors are hidden.
#'
#' @param step Character. "trial" puts random doctors through every step and shows no
#'   count. "full" checks the locked group sizes and then counts everyone.
#' @param reference_path Character. The OBGYN list of the main run. Its doctors are
#'   left out of the urologists.
#' @param link_paths Character. The same profile ID link files, in the same
#'   order, as the main run. Use character() for none.
#' @param payment_class_path Character. The bladder drug list of the main run.
#' @param locked_path Character. The main run's estimates.csv. The two group sizes in
#'   its "Main analysis" row are the lock. Used only by the full step.
#' @param table_folder Character. Folder for the new tables. Keep it apart from
#'   the folders of the earlier runs.
#' @param settings List from study_settings(). Leave it alone for the real study.
#' @param trial_doctors Number. Random doctors of each kind in the trial.
#' @param database_paths Named character with "payments", "partd" and
#'   "partd_later". NULL finds the first two on the external drive and the third
#'   from MYRBETRIQ_PARTD_LATER_DUCKDB.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list of tables of group totals: steps, years, links and
#'   reading. After "trial", only lock, which is NA.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom DBI dbDisconnect
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Try every step on 5,000 random doctors of each kind. No count is shown.
#' run_urologist_count(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_urologists",
#'   settings = study_settings(),
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' #> [myrbetriq_study] Trial passed. Everything ran. No count is shown.
#'
#' # 2. The full count, with the main run's two link files in the same order.
#' counted <- run_urologist_count(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_urologists",
#'   settings = study_settings(),
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' counted$steps
#' #> Nine rows, from every urologist in the files to the two groups.
#'
#' # 3. The full count, naming all three database files and logging nothing.
#' counted <- run_urologist_count(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_urologists",
#'   settings = study_settings(),
#'   trial_doctors = 5000,
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb",
#'                      partd_later = "medicare_partd_2023_2024.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' counted$reading
#' #> One row, with the rule fixed on the study page applied.
#' }
run_urologist_count <- function(step = "trial",
                                reference_path = "inputs/obgyn_reference_list.csv",
                                link_paths = character(),
                                payment_class_path = "inputs/Payment_Class.csv",
                                locked_path = "tables/estimates.csv",
                                table_folder = "tables_urologists",
                                settings = study_settings(),
                                trial_doctors = 5000,
                                database_paths = NULL,
                                open_connection = open_databases,
                                verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(step), step %in% c("trial", "full"))
  assertthat::assert_that(is.character(link_paths), all(file.exists(link_paths)))
  for (input_path in list(reference_path, payment_class_path)) {
    assertthat::assert_that(assertthat::is.string(input_path), file.exists(input_path))
  }
  assertthat::assert_that(assertthat::is.string(locked_path),
                          step == "trial" || file.exists(locked_path))
  assertthat::assert_that(assertthat::is.string(table_folder), is.list(settings))
  assertthat::assert_that(assertthat::is.count(trial_doctors),
                          is.function(open_connection), assertthat::is.flag(verbose))
  trial <- step == "trial"
  trial_size <- if (trial) trial_doctors
  log_step(verbose, "Urologist count, step: ", step, ". Link files: ",
           length(link_paths), ". Lock: ", locked_path, ". Tables: ", table_folder)
  if (is.null(database_paths)) {
    database_paths <- find_study_databases(verbose, with_later_files = TRUE)
  }
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  later_tables <- describe_later_partd(connection, verbose)
  if (!setequal(later_tables$service_year, 2023:2024)) {
    stop("The count needs the 2023 and the 2024 Part D files. Nothing was run.")
  }
  sources <- describe_sources(connection, settings, verbose)

  log_step(verbose, "Counting the main analysis's OBGYNs first, as the lock")
  obgyn_records <- load_study_records(connection, sources, reference_path, link_paths,
                                      payment_class_path, settings, trial_size, verbose)
  obgyn_count <- count_doctors(obgyn_records, settings, settings$payment_years)
  if (!trial) {
    confirm_group_sizes(obgyn_count, locked_path)
    log_step(verbose, "Both group sizes match the locked ones")
  }

  records <- load_urologists(connection, sources, later_tables, reference_path,
                             link_paths, payment_class_path, settings, trial_size,
                             verbose)
  duplicated_rows <- anyDuplicated(records$doctor_years[c("npi", "service_year")]) +
    anyDuplicated(records$payment_months[c("npi", "payment_month")])
  assertthat::assert_that(duplicated_rows == 0, msg = "A doctor is in the records twice")
  counted <- count_doctors(records, settings)
  reading <- tibble::tibble(question = "Could urologists be studied with this plan?",
    reading = read_urologist_count(records$links$linked_share, counted$paid_through_2021,
                                   counted$comparison_through_2021,
                                   settings$smallest_link_share,
                                   settings$smallest_paid_group))
  shown <- list(steps = hide_step_counts(counted$steps),
                years = hide_year_counts(counted$by_year), links = records$links,
                reading = reading)
  if (trial) {
    log_step(verbose, "Trial passed. Everything ran. No count is shown.")
    return(invisible(list(lock = NA)))
  }
  for (table_name in names(shown)) {
    file_name <- paste0("urologist_", table_name)
    write_table(shown[[table_name]], file_name, table_folder, verbose)
    log_table(verbose, file_name, shown[[table_name]])
  }
  log_step(verbose, "Count finished. The main result and the OBGYN paper are unchanged.")
  invisible(shown)
}

# The two sizes of the locked main analysis, from the same counting function.
#' @importFrom dplyr filter
#' @importFrom readr read_csv
#' @noRd
confirm_group_sizes <- function(counted, locked_path) {
  locked <- readr::read_csv(locked_path, show_col_types = FALSE) |>
    dplyr::filter(.data$analysis == "Main analysis")
  same <- nrow(locked) == 1 &&
    as.numeric(locked$paid_doctors) == counted$paid_through_2021 &&
    as.numeric(locked$comparison_doctors) == counted$comparison_through_2021
  if (!same) stop("The group sizes differ from the locked ones. Nothing more was run.")
  TRUE
}
