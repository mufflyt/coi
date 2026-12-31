# The main run's loading steps, for urologists. A urologist is an NPI that Medicare's
# 2013 or 2014 file by drug calls Urology. Anyone the same files or the reference
# list call an OBGYN is left out, because those doctors are already in the study.
#' @importFrom DBI dbExecute dbGetQuery
#' @importFrom dplyr filter select
#' @importFrom purrr pmap_chr
#' @importFrom tibble as_tibble tibble
#' @noRd
load_urologists <- function(connection, sources, later_tables, reference_path,
                            link_paths, payment_class_path, settings, trial_size,
                            verbose) {
  early_tables <- dplyr::filter(sources$partd_tables,
                                .data$service_year %in% settings$eligibility_years)
  load_study_group(connection, sources$partd_tables, reference_path, settings)
  DBI::dbExecute(connection,
                 "CREATE OR REPLACE TABLE ObgynGroup AS SELECT NPI FROM StudyGroup")
  selects <- purrr::pmap_chr(early_tables, \(table_name, ...) sprintf(paste(
    "SELECT trim(CAST(Prscrbr_NPI AS VARCHAR)) AS NPI FROM partd.\"%s\"",
    "WHERE trim(Prscrbr_Type) = 'Urology'"), table_name))
  limit_sql <- if (is.null(trial_size)) "" else
    sprintf(" ORDER BY hash(NPI || '%d'), NPI LIMIT %d", settings$random_seed,
            as.integer(trial_size))
  DBI::dbExecute(connection, paste0(
    "CREATE OR REPLACE TABLE StudyGroup AS SELECT NPI FROM (",
    paste(selects, collapse = " UNION "), ") WHERE length(NPI) = 10 ",
    "AND NPI NOT IN (SELECT NPI FROM ObgynGroup)", limit_sql))
  DBI::dbExecute(connection,
                 "CREATE OR REPLACE TABLE PaymentGroup AS SELECT NPI FROM StudyGroup")
  n_urologists <- DBI::dbGetQuery(connection, "SELECT COUNT(*) AS n FROM StudyGroup")$n
  if (n_urologists == 0) stop("No prescriber is called Urology in the 2013 or 2014 file")

  partd_tables <- dplyr::bind_rows(
    dplyr::mutate(sources$partd_tables, database_name = "partd"), later_tables)
  payment_tables <- dplyr::filter(sources$payment_tables,
                                  .data$program_year %in% partd_tables$service_year)
  log_step(verbose, "Loading urologists, ", min(partd_tables$service_year), " to ",
           max(partd_tables$service_year))
  load_prescriber(connection, partd_tables)
  build_profile_lookup(connection, sources$payment_tables, link_paths, verbose)
  load_op(connection, payment_tables)
  split_payments(connection)
  add_class(connection, payment_class_path)
  combine_payments(connection)
  # The column on the studied drug is dropped at once, so nothing after can use it.
  doctor_years <- dplyr::select(build_doctor_years(connection), -"myrbetriq_claims",
                                -"state")
  list(doctor_years = doctor_years, payment_months = build_payment_months(connection),
       doctor_traits = tibble::tibble(npi = unique(doctor_years$npi),
         subspecialty = "Urology", gender = "Unknown", region = "All"),
       links = summarize_urology_links(connection, settings))
}

# How many urologists' profile IDs in the two years without an NPI could be linked.
# "Neurology" holds the letters of "urology", so the word must start after a mark.
#' @importFrom DBI dbGetQuery
#' @noRd
summarize_urology_links <- function(connection, settings) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste0(
    "SELECT COUNT(*) AS profiles, COUNT(NPI) AS linked, ",
    "round(COUNT(NPI) / COUNT(*), 4) AS linked_share FROM (",
    "SELECT PPI, MIN(NPI) AS NPI FROM OP_all WHERE Year IN (",
    paste(settings$eligibility_years, collapse = ", "),
    ") AND regexp_matches(specialty, '(^|[|/])\\s*urology') ",
    "AND length(PPI) > 0 GROUP BY PPI)")))
}
