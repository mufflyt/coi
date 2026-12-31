#' Myrbetriq payments and prescribing in the following calendar year
#'
#' Runs the primary analysis of plan version 1.0: after an OBGYN's first
#' industry payment about Myrbetriq, is the doctor more likely to prescribe it
#' in the next calendar year than similar OBGYNs not paid about it? The answer
#' is an association and never shows that a payment caused prescribing.
#'
#' The source databases are opened read-only. Only group totals are printed and
#' written, and groups of 1 to 10 doctors are hidden.
#'
#' @param step Character. "check" counts each file's rows and stops. "trial" puts
#'   100 random OBGYNs through every loading step and shows no result. "full"
#'   runs the stop checks and then every analysis.
#' @param reference_path Character. CSV with columns npi, subspecialty, gender
#'   and vesicare_2019_files (1 when the 2019 files show a Vesicare payment).
#' @param link_paths Character. CSV files that pair a CMS profile ID with an
#'   NPI, used for 2013 and 2014 payments. Use character() for none.
#' @param payment_class_path Character. The drug list, in the layout of the
#'   original Payment_Class.csv with Myrbetriq, Gemtesa and generic names added.
#' @param table_folder Character. Folder for the small tables of group totals.
#' @param settings List from study_settings(). Leave it alone for the real
#'   study, because the plan fixes every value.
#' @param database_paths Named character with "payments" and "partd", or NULL
#'   to find both files on the external drive.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection. The default opens DuckDB with both files read-only.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list: checks, flow, yearly_groups, estimates and
#'   reading. After "check" or "trial" only the parts that ran are in it.
#'
#' @importFrom assertthat assert_that is.flag is.string
#' @importFrom purrr imap list_rbind
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Look at the files on the drive. Payments and claims aren't joined.
#' run_myrbetriq_study(
#'   step = "check",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   table_folder = "tables",
#'   settings = study_settings(),
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' #> [myrbetriq_study] Tables found, by year
#' #> [myrbetriq_study] Rows, profile IDs and NPIs, beside your notes
#' #> [myrbetriq_study] File check passed. Payments and claims were not joined.
#'
#' # 2. Put 100 random OBGYNs through every loading step, with one link file.
#' run_myrbetriq_study(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = "~/Dropbox/Lo_and_Muffly/OP_Matched_smaller.csv",
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   table_folder = "tables",
#'   settings = study_settings(),
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' #> [myrbetriq_study] Trial passed with 100 doctors. No result is shown.
#'
#' # 3. The full study, naming both database files.
#' full_study <- run_myrbetriq_study(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = "~/Dropbox/Lo_and_Muffly/OP_Matched_smaller.csv",
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   table_folder = "tables",
#'   settings = study_settings(),
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb"),
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' full_study$reading
#' #> One sentence that applies the plan's reading rules.
#' }
run_myrbetriq_study <- function(step = "check",
                                reference_path = "inputs/obgyn_reference_list.csv",
                                link_paths = character(),
                                payment_class_path = "inputs/Payment_Class.csv",
                                table_folder = "tables",
                                settings = study_settings(),
                                database_paths = NULL,
                                open_connection = open_databases,
                                verbose = TRUE) {
  assertthat::assert_that(assertthat::is.string(step),
                          step %in% c("check", "trial", "full"))
  assertthat::assert_that(assertthat::is.string(reference_path),
                          file.exists(reference_path))
  assertthat::assert_that(is.character(link_paths), all(file.exists(link_paths)))
  assertthat::assert_that(assertthat::is.string(payment_class_path),
                          file.exists(payment_class_path))
  assertthat::assert_that(assertthat::is.string(table_folder), is.list(settings))
  assertthat::assert_that(is.function(open_connection), assertthat::is.flag(verbose))
  log_step(verbose, "Step: ", step, ". Reference list: ", basename(reference_path),
           ". Link files: ", length(link_paths), ". Tables: ", table_folder)
  if (is.null(database_paths)) {
    database_paths <- c(
      payments = resolve_duckdb("open_payments_data/open_payments_merged_2013_2024.duckdb",
                                "MufflySamsung*", env_var = "MYRBETRIQ_PAYMENTS_DUCKDB",
                                quiet = !verbose),
      partd = resolve_duckdb("medicare_partd.duckdb", "MufflySamsung*",
                             env_var = "MYRBETRIQ_PARTD_DUCKDB", quiet = !verbose))
  }
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  save_table <- \(group_totals, table_name)
    write_table(group_totals, table_name, table_folder, verbose)
  sources <- describe_sources(connection, settings, verbose, save_table)
  if (step == "check") {
    source_counts <- compare_with_notes(connection, sources)
    log_table(verbose, "Rows, profile IDs and NPIs, beside your notes", source_counts)
    save_table(source_counts, "source_counts")
    log_step(verbose, "File check passed. Payments and claims were not joined.")
    return(invisible(list(sources = sources)))
  }
  trial <- step == "trial"
  records <- load_study_records(connection, sources, reference_path, link_paths,
                                payment_class_path, settings,
                                if (trial) settings$trial_doctors, verbose)
  checks <- run_stop_checks(records, settings, verbose, trial)
  save_table(checks, paste0("checks_", step))
  save_table(records$npi_by_year, paste0("npi_by_year_", step))
  stop_if_failed(checks)
  analyses <- list_analyses(records, settings)
  main_stack <- analyses[["Main analysis"]]()
  if (trial) {
    log_step(verbose, "Trial passed with ", nrow(records$doctor_traits),
             " doctors. No result is shown.")
    return(invisible(list(checks = checks)))
  }
  flow <- count_study_flow(records, main_stack, settings)
  yearly_groups <- count_yearly_groups(main_stack)
  estimates <- purrr::imap(analyses, \(build_stack, analysis)
    estimate_with_interval(build_stack(), analysis, settings, verbose)) |>
    purrr::list_rbind()
  reading <- read_result(estimates[1, ], estimates[2, ], settings$smallest_paid_group)
  save_table(hide_small_counts(flow, "doctors"), "study_flow")
  save_table(hide_small_counts(yearly_groups, c("paid_doctors", "comparison_doctors")),
             "yearly_groups")
  save_table(hide_small_counts(estimates, c("paid_doctors", "comparison_doctors")),
             "estimates")
  save_table(tibble::tibble(plan_version = "1.0", reading = reading), "reading")
  log_table(verbose, "Study flow", hide_small_counts(flow, "doctors"))
  log_table(verbose, "Estimates, as shares",
            hide_small_counts(estimates, c("paid_doctors", "comparison_doctors")))
  log_step(verbose, reading)
  invisible(list(checks = checks, flow = flow, yearly_groups = yearly_groups,
                 estimates = estimates, reading = reading))
}
