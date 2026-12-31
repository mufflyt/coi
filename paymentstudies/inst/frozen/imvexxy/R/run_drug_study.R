#' Run the payments and prescribing study for one drug
#'
#' Repeats the mirabegron study with the drug you choose: after an OBGYN's first
#' industry payment about the drug, is the doctor more likely to prescribe it in the
#' next calendar year than similar OBGYNs not paid about it? The answer is an
#' association and never shows that a payment caused prescribing.
#'
#' The steps go in order. "check" loads the files, shows which product names
#' count as the drug, and counts payments and prescribers by year without putting
#' the two together. "trial" sends random doctors through every analysis and shows no
#' result. "validate" needs the choices written down with write_study_choices(). It asks
#' whether the real files can be trusted for this drug: the names, the links, what is
#' missing, who was left out and what came before the first payment. It never reads
#' prescribing after a payment. "full" runs the stop checks and then the analyses. For a
#' drug under the common protocol it won't start before "validate".
#'
#' Databases are opened read-only. Only group totals are printed and written, groups
#' of 1 to 10 doctors are hidden, and a count that Medicare hides is never read as
#' zero.
#'
#' @param drug A drug from choose_drug() or ready_made_drug().
#' @param step Character. "check", "payments" (how often the drug is named alone, and
#'   with what), "trial", "validate" or "full".
#' @param analyses Character. "all", or any of "main" (the main analysis, its earlier
#'   trend and six sensitivity analyses), "added" (Table 1, years around the payment,
#'   payment types and amounts, subgroups), "contact" (earlier contact with industry,
#'   timing, trend taken out), "dose" (dollars and number of payments) and
#'   "hidden_counts" (number of claims with hidden counts as 0 and 10, and the longer
#'   earlier trend). "safeguards" is the common protocol's own part (without the 2022
#'   list, which way the association runs, how the drug was named). "all" leaves it out
#'   under the mirabegron plan. "main" always runs.
#' @param reference_path Character. CSV with columns npi, subspecialty, gender and
#'   vesicare_2019_files. It holds NPIs, so keep it private.
#' @param link_paths Character. CSV files that pair a CMS profile ID with an NPI, for
#'   2013 and 2014 payments. An earlier file wins. character() for none.
#' @param table_folder Character or NULL. Folder for the tables. NULL uses
#'   studies/<drug>/tables.
#' @param validation_folder Character or NULL. Folder for the tables of "validate". NULL
#'   uses studies/<drug>/validation.
#' @param choices_path Character or NULL. The file from write_study_choices(). NULL
#'   uses studies/<drug>/choices.md.
#' @param saved_estimates_path Character or NULL. The estimates.csv of an earlier
#'   run. When given, the full step stops unless its main result is the same.
#' @param rules List from study_rules().
#' @param bands_path Character. The dollar bands of Docs for Dollars.
#' @param database_paths Named character with "payments", "partd" and, for 2023 and
#'   2024, "partd_later". NULL finds them on the external drive.
#' @param open_connection Function that takes database_paths and returns an open
#'   connection. The default opens DuckDB with every file read-only.
#' @param verbose Logical. TRUE logs the inputs, each step, the tables and the path
#'   of every file written.
#'
#' @return Invisibly, a list. "check" gives names_found, payments_by_year and
#'   claims_by_year. "trial" gives checks. "validate" gives its tables, validity_checks
#'   first. "full" gives checks, flow, yearly_groups,
#'   estimates, reading and the tables of the other analyses.
#'
#' @importFrom assertthat assert_that is.flag is.string
#' @importFrom DBI dbDisconnect
#' @importFrom purrr imap list_rbind
#' @importFrom rlang .data
#' @importFrom tibble tibble
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Look at a drug's names and yearly counts. Payments and prescribing
#' #    aren't put together, so nothing about the answer is seen.
#' vesicare <- ready_made_drug("solifenacin", last_year = 2022, verbose = FALSE)
#' first_look <- run_drug_study(
#'   drug = vesicare,
#'   step = "check",
#'   analyses = "all",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   table_folder = "studies/vesicare/tables",
#'   validation_folder = "studies/vesicare/validation",
#'   choices_path = "studies/vesicare/choices.md",
#'   saved_estimates_path = NULL,
#'   rules = study_rules(),
#'   bands_path = "inputs/dollar_bands.csv",
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' first_look$names_found
#' #> One row for each product name, saying whether it counts and why.
#'
#' # 2. The full study, once the choices are written down.
#' write_study_choices(vesicare, already_known = "The mirabegron result")
#' whole_study <- run_drug_study(
#'   drug = vesicare,
#'   step = "full",
#'   analyses = "all",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   table_folder = "studies/vesicare/tables",
#'   validation_folder = "studies/vesicare/validation",
#'   choices_path = "studies/vesicare/choices.md",
#'   saved_estimates_path = NULL,
#'   rules = study_rules(),
#'   bands_path = "inputs/dollar_bands.csv",
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' whole_study$reading$reading[1]
#' #> One sentence that applies the reading rules.
#'
#' # 3. Mirabegron again, only its main analysis, and only if it gives the
#' #    locked study's own result. Both database files are named.
#' mirabegron <- ready_made_drug("mirabegron", last_year = 2022, verbose = FALSE)
#' write_study_choices(mirabegron, already_known = "All of its results")
#' same_again <- run_drug_study(
#'   drug = mirabegron,
#'   step = "full",
#'   analyses = "main",
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   table_folder = "studies/myrbetriq/tables",
#'   validation_folder = "studies/myrbetriq/validation",
#'   choices_path = "studies/myrbetriq/choices.md",
#'   saved_estimates_path = "../myrbetriq_study/tables/estimates.csv",
#'   rules = study_rules(),
#'   bands_path = "inputs/dollar_bands.csv",
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' same_again$estimates[1, c("paid_doctors", "difference")]
#' }
run_drug_study <- function(drug = ready_made_drug("mirabegron", verbose = FALSE),
                           step = "check", analyses = "all",
                           reference_path = "inputs/obgyn_reference_list.csv",
                           link_paths = character(), table_folder = NULL,
                           validation_folder = NULL, choices_path = NULL,
                           saved_estimates_path = NULL,
                           rules = study_rules(), bands_path = "inputs/dollar_bands.csv",
                           database_paths = NULL, open_connection = open_databases,
                           verbose = TRUE) {
  check_run_inputs(step, analyses, reference_path, link_paths, saved_estimates_path,
                   bands_path, open_connection, verbose)
  settings <- build_settings(drug, rules)
  if (is.null(table_folder)) table_folder <- study_file(drug, "tables")
  if (is.null(choices_path)) choices_path <- study_file(drug, "choices.md")
  if (is.null(validation_folder)) validation_folder <- study_file(drug, "validation")
  if (step == "validate") table_folder <- validation_folder
  if (step == "payments") table_folder <- file.path(dirname(table_folder), "payments")
  log_step(verbose, "Drug: ", drug$drug_name, ". Step: ", step, ". Analyses: ",
           paste(analyses, collapse = ", "))
  log_step(verbose, "Reference list: ", basename(reference_path), ". Link files: ",
           length(link_paths), ". Tables: ", table_folder)
  full <- step == "full"
  fingerprint <- if (step %in% c("validate", "full")) confirm_choices(
    drug, rules, choices_path, table_folder, verbose)
  if (full) confirm_validated(drug, fingerprint, validation_folder, verbose)
  if (is.null(database_paths)) database_paths <- find_study_databases(settings, verbose)
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  save_table <- \(group_totals, table_name, quiet = FALSE) if (step != "trial") {
    if (table_name == "validity_checks") group_totals$choices_fingerprint <- fingerprint
    write_table(group_totals, table_name, table_folder, verbose && !quiet)
    log_table(verbose && !quiet, table_name, group_totals)
  }
  sources <- describe_sources(connection, settings, verbose, save_table)
  if (step == "check") save_table(compare_with_notes(connection, sources),
                                  "source_counts")
  records <- load_study_records(connection, sources, reference_path, link_paths, drug,
                                settings, if (step == "trial") rules$trial_doctors,
                                verbose)
  if (step == "payments") return(invisible(run_payments_step(
    connection, sources, records, drug, settings, save_table, verbose)))
  save_table(show_names_found(records$names_found), "names_found")
  if (step == "validate") {
    save_table(describe_run(database_paths, link_paths, fingerprint), "run_record")
    stop_checks <- run_stop_checks(records, settings, verbose)
    save_table(stop_checks, "checks")
    return(invisible(run_validation(
      connection, sources, records, \(other_settings) load_study_records(
        connection, sources, reference_path, link_paths, drug, other_settings, NULL,
        FALSE), stop_checks, drug, settings, save_table, verbose)))
  }
  if (step == "check") return(invisible(finish_check(records, settings, save_table,
                                                     verbose)))
  checks <- run_stop_checks(records, settings, verbose, trial = !full)
  save_table(checks, "checks")
  save_table(records$npi_by_year, "npi_by_year")
  stop_if_failed(checks)
  if (!full) settings[c("bootstrap_samples", "smallest_subgroup",
                        "smallest_prescribers")] <- list(2, 2, 0)
  study <- run_main_analysis(records, settings, saved_estimates_path, full, save_table,
                             verbose)
  settings$main_estimates <- study$raw_estimates
  wanted <- if (!"all" %in% analyses) intersect(names(added_parts()), analyses) else
    if (drug$protocol == "common") names(added_parts()) else
      setdiff(names(added_parts()), "safeguards")
  if (!study$can_go_on) wanted <- character()
  parts <- purrr::imap(added_parts()[wanted], \(run_part, part_name) {
    log_step(verbose, "Analyses: ", part_name)
    run_part(records, study$main_stack, settings, bands_path, save_table,
             verbose && full)
  })
  if (!full) {
    log_step(verbose, "Trial passed with ", nrow(records$doctor_traits),
             " doctors. Every analysis ran. No result is shown.")
    return(invisible(list(checks = checks)))
  }
  reading <- c(list(study$reading), purrr::map(parts, "reading")) |>
    purrr::list_rbind()
  reading$choices_fingerprint <- fingerprint
  save_table(reading, "reading")
  save_table(describe_run(database_paths, link_paths, fingerprint), "run_record")
  log_step(verbose, study$reading$reading[1])
  invisible(c(list(checks = checks), study[c("flow", "yearly_groups", "estimates")],
              list(reading = reading),
              unlist(unname(purrr::map(parts, "tables")), recursive = FALSE)))
}

#' @noRd
check_run_inputs <- function(step, analyses, reference_path, link_paths,
                             saved_estimates_path, bands_path, open_connection, verbose) {
  assertthat::assert_that(assertthat::is.string(step), step %in%
    c("check", "payments", "trial", "validate", "full"), msg = paste(
      "step must be \"check\", \"payments\", \"trial\", \"validate\" or \"full\""))
  known <- c("all", "main", names(added_parts()))
  assertthat::assert_that(is.character(analyses), all(analyses %in% known),
    msg = paste("analyses can be", paste(known, collapse = ", ")))
  assertthat::assert_that(assertthat::is.string(reference_path),
    file.exists(reference_path), msg = paste0("No reference list at ", reference_path,
      ". It is the study's list of OBGYNs, obgyn_reference_list.csv. Copy it there"))
  assertthat::assert_that(is.character(link_paths), all(file.exists(link_paths)),
                          msg = "A link file wasn't found")
  assertthat::assert_that(is.null(saved_estimates_path) ||
    file.exists(saved_estimates_path), msg = "No file at saved_estimates_path")
  assertthat::assert_that(assertthat::is.string(bands_path), file.exists(bands_path),
                          msg = "No dollar bands at bands_path")
  assertthat::assert_that(is.function(open_connection), assertthat::is.flag(verbose))
}

# Counts by year, payments and claims apart, and whether there are enough doctors.
#' @importFrom dplyr full_join n_distinct
#' @noRd
finish_check <- function(records, settings, save_table, verbose) {
  first_payments <- describe_doctors(records, settings, "n_drug", settings$clean_months)
  can_count <- !first_payments$paid_in_clean_period &
    (!settings$need_class_drug | first_payments$early_class_claims > 0)
  years <- settings$data_years
  count_in <- \(values) vapply(years, \(year) sum(values %in% year), numeric(1))
  # The stop checks also read the payments of listed doctors outside the study.
  payment_rows <- dplyr::filter(records$payment_months, .data$n_drug > 0,
                                .data$npi %in% records$doctor_traits$npi)
  paid_pairs <- unique(data.frame(npi = payment_rows$npi,
    year = as.integer(format(payment_rows$payment_month, "%Y"))))
  claim_rows <- records$doctor_years[records$doctor_years$drug_claims > 0, ]
  payments_by_year <- tibble::tibble(
    year = years, doctors_paid = count_in(paid_pairs$year),
    first_paid_in_study_group = count_in(first_payments$first_payment_year[can_count]),
    payment_year_counted = years %in% settings$payment_years)
  claims_by_year <- tibble::tibble(year = years,
    doctors_with_visible_claims = count_in(claim_rows$service_year))
  save_table(hide_small_counts(payments_by_year, c("doctors_paid",
                                                   "first_paid_in_study_group")),
             "payments_by_year")
  save_table(hide_small_counts(claims_by_year, "doctors_with_visible_claims"),
             "claims_by_year")
  could_count <- sum(payments_by_year$first_paid_in_study_group[
    payments_by_year$payment_year_counted])
  log_step(verbose, "Doctors first paid in the years counted, before the rule that they ",
           "are active each year: ", hide_small_counts(data.frame(count = could_count),
                                                      "count")$count, ". ",
           if (could_count < settings$smallest_subgroup) "Too few for an estimate" else
             if (could_count < settings$smallest_paid_group)
               "Enough for a pilot estimate only" else "Enough to go on")
  run_stop_checks(records, settings, verbose)
  log_step(verbose, "Check finished. Payments and claims were not put together.")
  list(names_found = show_names_found(records$names_found),
       payments_by_year = payments_by_year, claims_by_year = claims_by_year)
}

#' @importFrom dplyr mutate
#' @noRd
run_main_analysis <- function(records, settings, saved_estimates_path, full, save_table,
                              verbose) {
  main_stack <- stack_comparisons(records, yearly_comparisons(settings$payment_years),
                                  settings)
  prescribers <- count_prescribers(main_stack)
  enough_prescribers <- prescribers >= settings$smallest_prescribers
  analyses <- if (enough_prescribers) list_analyses(records, settings) else
    list("Main analysis" = main_stack, "Earlier trend" = "The main analysis wasn't done")
  estimates <- if (enough_prescribers) {
    purrr::imap(analyses, \(build_stack, analysis) estimate_if_enough(
      build_stack, analysis, settings, verbose && full)) |> purrr::list_rbind()
  } else {
    rbind(no_estimate("Main analysis", dplyr::n_distinct(main_stack$npi[main_stack$paid]),
                      dplyr::n_distinct(main_stack$npi[!main_stack$paid]), paste(
                        "fewer than", settings$smallest_prescribers,
                        "of these doctors visibly prescribe the drug")),
          no_estimate("Earlier trend", NA, NA, analyses[["Earlier trend"]]))
  }
  if (!is.null(saved_estimates_path) && full) {
    confirm_main_result(estimates[1, ], saved_estimates_path)
    log_step(verbose, "The main result matches the one in ", saved_estimates_path)
  }
  flow <- count_study_flow(records, main_stack, settings)
  flow$doctors <- hide_flow_counts(flow$doctors)
  yearly_groups <- dplyr::mutate(count_yearly_groups(main_stack),
    paid_doctors = hide_counts_in_set(.data$paid_doctors),
    comparison_doctors = hide_small_counts(data.frame(count = .data$comparison_doctors),
                                           "count")$count)
  reading <- read_result(estimates[1, ], estimates[2, ], settings$smallest_paid_group)
  raw_estimates <- estimates
  estimates <- hide_small_shares(estimates)
  save_table(flow, "study_flow")
  save_table(yearly_groups, "yearly_groups")
  save_table(hide_small_counts(estimates, c("paid_doctors", "comparison_doctors")),
             "estimates")
  list(main_stack = main_stack, estimates = estimates, raw_estimates = raw_estimates,
       flow = flow,
       yearly_groups = yearly_groups, can_go_on = !is.na(estimates$difference[1]),
       reading = tibble::tibble(part = "Main analysis", reading = reading))
}

# What each word in "analyses" runs.
#' @noRd
added_parts <- function() {
  list(safeguards = run_safeguard_part, added = run_added_part,
       contact = run_contact_part, dose = run_dose_part, hidden_counts = run_hidden_counts_part)
}

#' @noRd
note_part <- function(part, reading) tibble::tibble(part = part, reading = reading)

#' @importFrom purrr keep map
#' @noRd
run_added_part <- function(records, main_stack, settings, bands_path, save_table,
                           verbose) {
  missing_early <- hide_small_counts(count_missing_early(records, settings),
                                     c("doctors", "no_early_row"))
  save_table(missing_early, "missing_early")
  table_1 <- hide_table_1(build_table_1(main_stack, records, settings))
  save_table(table_1, "table_1")
  added_estimates <- estimate_added_analyses(
    list_added_analyses(records, settings), settings,
    \(rows) save_table(rows, "added_estimates", quiet = TRUE), verbose)
  save_table(added_estimates, "added_estimates")
  drift_stacks <- purrr::map(list_drift_comparisons(settings), \(comparisons)
    stack_comparisons(records, comparisons, settings)) |>
    purrr::keep(has_enough_doctors, settings$smallest_subgroup)
  tables <- list(table_1 = table_1, added_estimates = added_estimates,
    drift_bounds = bound_if_possible(drift_stacks, settings),
    relative_size = relative_size(main_stack, settings),
    payment_year_average = purrr::map(year_groups(settings$payment_years),
      \(years_kept) main_stack[main_stack$comparison_id %in% years_kept, ]) |>
      purrr::keep(\(stacked) sum(stacked$paid) >= settings$smallest_subgroup) |>
      average_payment_years(settings))
  for (table_name in c("drift_bounds", "relative_size", "payment_year_average")) {
    save_table(tables[[table_name]], table_name)
  }
  list(tables = tables, reading = note_part("Added analyses", paste(
    "Tables only. They describe the main result and don't replace it.")))
}

#' @importFrom tibble tibble
#' @noRd
bound_if_possible <- function(drift_stacks, settings) {
  if (!all(c("main", "last_drift") %in% names(drift_stacks))) {
    return(tibble::tibble(assumption = no_trend_reason(), drift_size = NA_real_,
                          smallest = NA_real_, largest = NA_real_, low = NA_real_,
                          high = NA_real_))
  }
  bound_drift(estimate_together(drift_stacks, settings), c(0.5, 1, 1.5, 2))
}

#' @importFrom dplyr mutate rename_with
#' @importFrom purrr imap keep list_rbind
#' @importFrom stringr str_replace
#' @noRd
run_contact_part <- function(records, main_stack, settings, bands_path, save_table,
                             verbose) {
  enough <- \(stacked) has_enough_doctors(stacked, settings$smallest_subgroup)
  counts <- c("paid_doctors", "comparison_doctors")
  contact_stacks <- stack_contact(records, settings)
  balance <- hide_contact_balance(balance_contact(contact_stacks[["1a Adjusted"]]$main,
                                                  settings$labels$related))
  contact <- purrr::imap(contact_stacks, \(stacks, version) purrr::imap(
    stacks[intersect(c("main", "last_drift"), names(stacks))], \(stacked, part)
      estimate_if_enough(stacked, paste0(version, ": ", if (part == "main") "main" else
        "earlier trend"), settings, verbose)) |> purrr::list_rbind()) |>
    purrr::list_rbind() |>
    hide_small_shares()
  drift_bounds <- purrr::imap(contact_stacks, \(stacks, version)
    dplyr::mutate(bound_if_possible(purrr::keep(stacks, enough), settings),
                  version = version, .before = 1)) |> purrr::list_rbind()
  timing <- purrr::imap(list_timing(records, settings), \(build_stack, analysis)
    estimate_if_enough(build_stack, analysis, settings, verbose)) |>
    purrr::list_rbind() |>
    hide_small_shares() |>
    hide_small_counts(counts) |>
    dplyr::rename_with(\(column) column |> stringr::str_replace("^paid_", "early_") |>
                         stringr::str_replace("^comparison_", "late_"))
  trend_removed <- estimate_trend_removed(records, settings, settings$smallest_subgroup)
  if (ncol(trend_removed) == 0) trend_removed <- tibble::tibble(note = no_trend_reason())
  tables <- list(contact_balance = balance,
                 contact_estimates = hide_small_counts(contact, counts),
                 contact_drift_bounds = drift_bounds, timing_estimates = timing,
                 trend_removed = trend_removed)
  purrr::iwalk(tables, save_table)
  list(tables = tables, reading = note_part("Contact, timing and trend", paste(
    "Tables only. A joint band that includes zero doesn't lift \"descriptive only\".")))
}

#' @noRd
run_dose_part <- function(records, main_stack, settings, bands_path, save_table,
                          verbose) {
  dose <- if (length(settings$trend_years) > 0) estimate_dose_response(
    records, main_stack, bands_path, settings, settings$smallest_subgroup, verbose)
  if (is.null(dose)) {
    return(list(tables = list(), reading = note_part("Dollars and payments", paste(
      "Not done: too few newly paid doctors with none visible in the two years before,",
      "or no payment year with two readable years before it."))))
  }
  answer <- read_dose_answer(dose$slopes, dose$bands, settings$labels$control)
  tables <- list(
    dose_slopes = hide_dose_counts(dose$slopes), dose_bands = hide_dose_bands(dose$bands),
    dose_against_unpaid = hide_small_counts(dose$unpaid, c("paid_doctors",
                                                           "comparison_doctors")),
    dose_reading = answer)
  purrr::iwalk(tables, save_table)
  list(tables = tables, reading = note_part("Dollars and payments",
    paste0("Exploratory: ", answer$reading[answer$question == "Answer"], ".")))
}

#' @importFrom dplyr mutate
#' @noRd
run_hidden_counts_part <- function(records, main_stack, settings, bands_path, save_table,
                                   verbose) {
  claims <- estimate_claims(records, settings, settings$smallest_subgroup, verbose)
  tables <- list(hidden_counts = dplyr::mutate(
    hide_small_counts(claims, c("paid_doctors", "comparison_doctors")),
    crude_difference = NULL, p_value = NULL))
  long_trend <- estimate_long_trend(records, settings, settings$smallest_subgroup)
  if (!is.null(long_trend)) {
    later_paid <- estimate_later_paid(records, settings, settings$smallest_subgroup)
    tables <- c(tables, list(
      long_trend = long_trend$points, long_trend_bounds = long_trend$bounds,
      long_trend_summary = summarise_long_trend(long_trend, later_paid)))
  }
  purrr::iwalk(tables, save_table)
  list(tables = tables, reading = rbind(
    note_part("Number of claims, hidden counts", read_claims(claims)),
    note_part("Longer earlier trend", read_long_trend(long_trend))))
}
