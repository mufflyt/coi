#' Give the chance of prescribing more Myrbetriq after a payment for it
#'
#' Runs Addendum 8 of December 29, 2026, written after every earlier result was seen.
#' All of it is exploratory. It compares newly paid doctors with doctors unpaid through
#' the same following year, on the main analysis's own rows, and gives:
#' 1. the odds and the chance of prescribing more in the year after a first payment,
#'    with the doctor's traits in the same model, in seven versions;
#' 2. the ratio of expected claims from a negative binomial model that reads a hidden
#'    count as 0 to 10;
#' 3. first and later food and beverage payments by year;
#' 4. the main estimate by quarter of the first payment;
#' 5. medians with quartiles for the paper's counts and dollars.
#' It shows an association and no cause. It changes neither the main result nor its
#' adjustment, and it stops unless the main result is first repeated.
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
#' @param districts_path Character. ACOG districts for all 50 states, DC and
#'   Puerto Rico, laid out like the old project's list.
#' @param locked_path Character. The main run's estimates.csv. Its "Main analysis"
#'   row is the lock.
#' @param table_folder Character. Folder for the new tables. Keep it apart from
#'   the folders of the earlier runs.
#' @param food_years Whole numbers. Calendar years of food and beverage payments.
#' @param settings List from study_settings(). Leave it alone for the real study.
#' @param trial_doctors Number. Random OBGYNs in the trial.
#' @param database_paths Named character with "payments" and "partd". NULL finds
#'   both on the external drive.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection.
#' @param verbose Logical. TRUE logs each step to the console.
#'
#' @return Invisibly, a list of tables of group totals: prescribing_plot,
#'   payment_versions, claims_ratio, payments_by_year, payment_quarters and medians.
#'   After "trial", only checks.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom DBI dbDisconnect
#' @importFrom dplyr bind_rows filter transmute
#' @importFrom readr read_csv
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Try everything on 5,000 random OBGYNs. No result is shown.
#' run_eighth_addendum(
#'   step = "trial",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   districts_path = "inputs/acog_districts_complete.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_eighth",
#'   food_years = 2013:2024,
#'   settings = study_settings(),
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' #> [myrbetriq_study] Trial passed. Everything ran. No result is shown.
#'
#' # 2. The full run, with the main run's two link files in the same order.
#' eighth <- run_eighth_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   districts_path = "inputs/acog_districts_complete.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_eighth",
#'   food_years = 2013:2024,
#'   settings = study_settings(),
#'   trial_doctors = 5000,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' eighth$prescribing_plot
#' #> The payment for Myrbetriq on top, then one row for each trait's level.
#'
#' # 3. Payments through 2022, naming both databases and logging nothing.
#' eighth <- run_eighth_addendum(
#'   step = "full",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   payment_class_path = "inputs/Payment_Class.csv",
#'   districts_path = "inputs/acog_districts_complete.csv",
#'   locked_path = "tables/estimates.csv",
#'   table_folder = "tables_eighth",
#'   food_years = 2013:2022,
#'   settings = study_settings(),
#'   trial_doctors = 5000,
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' eighth$claims_ratio
#' #> The ratio of expected claims, and whether the model was stable and fits.
#' }
run_eighth_addendum <- function(step = "trial",
                                reference_path = "inputs/obgyn_reference_list.csv",
                                link_paths = character(),
                                payment_class_path = "inputs/Payment_Class.csv",
                                districts_path = "inputs/acog_districts_complete.csv",
                                locked_path = "tables/estimates.csv",
                                table_folder = "tables_eighth",
                                food_years = 2013:2024,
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
  assertthat::assert_that(is.numeric(food_years), length(food_years) > 0)
  assertthat::assert_that(assertthat::is.count(trial_doctors))
  assertthat::assert_that(is.function(open_connection), assertthat::is.flag(verbose))
  trial <- step == "trial"
  log_step(verbose, "Addendum 8, step: ", step, ". Link files: ", length(link_paths),
           ". Lock: ", locked_path, ". Tables: ", table_folder)
  if (is.null(database_paths)) database_paths <- find_study_databases(verbose)
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  prepared <- prepare_added_run(connection, reference_path, link_paths,
                                payment_class_path, locked_path, settings, trial,
                                trial_doctors, verbose)
  records <- prepared$records
  if (trial) settings$bootstrap_samples <- 2
  save_one <- \(group_totals, table_name) {
    if (trial) return(invisible(NULL))
    write_table(group_totals, table_name, table_folder, verbose)
    log_table(verbose, table_name, group_totals)
  }
  districts <- readr::read_csv(districts_path, show_col_types = FALSE) |>
    dplyr::transmute(state = .data$State_Abbreviations,
                     district = .data$ACOG_District_of_medical_school)
  main_years <- yearly_comparisons(settings$payment_years)
  described <- describe_prescribing(records, main_years, districts, settings)
  assertthat::assert_that(
    identical(described$npi, prepared$main_stack$npi),
    identical(as.logical(described$at_least_11), as.logical(prepared$main_stack$after)),
    msg = "The rows differ from the main analysis's. Nothing was written.")

  log_step(verbose, "Part 5: medians with quartiles")
  medians <- hide_few_medians(list_medians(described, prepared$main_stack, records))
  save_one(medians, "medians")

  log_step(verbose, "Part 1: the plot, prescribing more after a payment")
  missing_doctors <- c("Gender" = length(unique(described$npi[is.na(described$gender)])),
    "ACOG district" = length(unique(described$npi[is.na(described$district)])))
  plot_rows <- lapply(c("More than the year before" = "more",
                        "At least 11 claims" = "at_least_11"), \(outcome_column)
    hide_traits(estimate_prescribing(described, outcome_column, settings)$traits,
                missing_doctors))
  plot_rows <- dplyr::bind_rows(plot_rows, .id = "outcome")
  save_one(plot_rows, "prescribing_plot")
  versions <- hide_version_shares(
    estimate_payment_versions(records, districts, settings, verbose))
  save_one(versions, "payment_versions")

  log_step(verbose, "Part 4: the quarter of the first payment")
  quarters <- hide_quarters(estimate_quarters(records, settings, verbose))
  save_one(quarters, "payment_quarters")

  log_step(verbose, "Part 2: the number of claims, hidden counts as 0 to 10")
  claims_ratio <- dplyr::bind_rows(
    estimate_claims_ratio(described, "Year after the payment", settings),
    estimate_claims_ratio(describe_prescribing(records, shift_to_earlier(main_years),
                                               districts, settings),
                          "One year earlier, before any payment", settings))
  save_one(claims_ratio, "claims_ratio")

  log_step(verbose, "Part 3: first and later payments, ", min(food_years), " to ",
           max(food_years))
  sources <- describe_sources(connection, settings, FALSE)
  food_tables <- dplyr::filter(sources$payment_tables,
                               .data$program_year %in% food_years)
  assertthat::assert_that(setequal(food_tables$program_year, food_years),
                          msg = "A year of payments is missing.")
  load_op(connection, food_tables)
  split_payments(connection)
  add_class(connection, payment_class_path)
  combine_payments(connection)
  by_year <- hide_first_and_later(count_first_and_later(load_food_payments(connection)))
  save_one(by_year, "payments_by_year")
  if (trial) {
    log_step(verbose, "Trial passed. Everything ran. No result is shown.")
    return(invisible(list(checks = prepared$checks)))
  }
  log_step(verbose, "Addendum 8 finished. The main result is unchanged.")
  invisible(c(prepared["checks"], list(
    prescribing_plot = plot_rows, payment_versions = versions,
    claims_ratio = claims_ratio, payments_by_year = by_year,
    payment_quarters = quarters, medians = medians)))
}
