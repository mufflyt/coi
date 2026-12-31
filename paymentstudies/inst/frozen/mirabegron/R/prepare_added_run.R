# What every added run does first: load the records, run the stop checks and, in the
# full step, stop unless the main result matches the locked one.
#' @importFrom dplyr n_distinct
#' @importFrom tibble tibble
#' @noRd
prepare_added_run <- function(connection, reference_path, link_paths,
                              payment_class_path, locked_path, settings, trial,
                              trial_doctors, verbose) {
  sources <- describe_sources(connection, settings, verbose)
  records <- load_study_records(connection, sources, reference_path, link_paths,
                                payment_class_path, settings,
                                if (trial) trial_doctors, verbose)
  checks <- run_stop_checks(records, settings, verbose, trial)
  stop_if_failed(checks)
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
  list(records = load_added_records(connection, records, verbose),
       main_stack = main_stack, checks = checks)
}
