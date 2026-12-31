# The old scripts in order: study group, profile match, 3_1 load, 3_2 build.
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr filter n_distinct
#' @importFrom rlang .data
#' @noRd
load_study_records <- function(connection, sources, reference_path, link_paths,
                               payment_class_path, settings, trial_size, verbose) {
  load_study_group(connection, sources$partd_tables, reference_path, settings, trial_size)
  log_step(verbose, "Loading Prescriber: Part D by drug, 2013 to 2022")
  load_prescriber(connection, sources$partd_tables)
  log_step(verbose, "Linking CMS profile IDs to NPIs")
  n_conflicts <- build_profile_lookup(connection, sources$payment_tables, link_paths,
                                      verbose)
  log_step(verbose, "Loading OP and PaySum: payments, 2013 to 2022")
  load_op(connection, dplyr::filter(sources$payment_tables,
                                    .data$program_year %in% settings$data_years))
  split_payments(connection)
  add_class(connection, payment_class_path)
  combine_payments(connection)
  link_summary <- summarize_links(connection, settings, n_conflicts)
  npi_by_year <- summarize_npi_years(connection)
  log_table(verbose, "OBGYN profile IDs in 2013 and 2014", link_summary)
  log_table(verbose, "OBGYN payment records with an NPI, by year", npi_by_year)
  doctor_years <- build_doctor_years(connection)
  payment_months <- build_payment_months(connection)
  reference_doctors <- tibble::as_tibble(
    DBI::dbGetQuery(connection, "SELECT * FROM reference_doctors"))
  log_step(verbose, "Built ", nrow(doctor_years), " doctor-years for ",
           dplyr::n_distinct(doctor_years$npi), " OBGYNs and ", nrow(payment_months),
           " doctor-months with a payment")
  list(doctor_years = doctor_years, payment_months = payment_months,
       doctor_traits = tidy_doctor_traits(doctor_years, reference_doctors),
       reference_doctors = reference_doctors, link_summary = link_summary,
       npi_by_year = npi_by_year)
}
