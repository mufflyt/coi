#' List the drugs the files could support
#'
#' Goes through the products named in payments to the study's OBGYNs and shows, for
#' each one, how many of them were paid about it, in which years, and how many
#' visibly prescribed something under the same brand name. Payments and prescribing
#' are counted apart and never compared, so a drug can be picked from this list
#' without seeing anything about its answer.
#'
#' The brand names are matched letter for letter, so a drug that payments spell
#' differently shows no prescribers here. run_drug_study() with step = "check" looks
#' at the spellings properly.
#'
#' @param smallest_doctors Number. Only products named in payments to at least this
#'   many OBGYNs are listed. The study draws no conclusion under 200 newly paid.
#' @param reference_path Character. The study's list of OBGYNs.
#' @param link_paths Character. The profile ID link files, as in run_drug_study().
#' @param last_year Number. The last year of files to read.
#' @param table_path Character or NULL. Where to save the list. NULL saves nothing.
#' @param database_paths Named character or NULL, as in run_drug_study().
#' @param open_connection Function that opens the databases.
#' @param verbose Logical. TRUE logs the inputs, each step and the list.
#'
#' @return A tibble: product_name, doctors_paid, first_year_paid, last_year_paid,
#'   doctors_prescribing, first_year_prescribed and last_year_prescribed.
#'
#' @importFrom assertthat assert_that is.count is.flag is.string
#' @importFrom DBI dbDisconnect dbGetQuery
#' @export
#'
#' @examples
#' \dontrun{
#' # 1. Every product that could give at least a pilot estimate.
#' candidates <- list_candidate_drugs(
#'   smallest_doctors = 50,
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   last_year = 2022,
#'   table_path = "studies/candidate_drugs.csv",
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#' #> One row for each product, most paid doctors first.
#'
#' # 2. Only the widely promoted ones, on screen.
#' list_candidate_drugs(
#'   smallest_doctors = 2000,
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = c("supplement.csv", "op_matched.csv"),
#'   last_year = 2022,
#'   table_path = NULL,
#'   database_paths = NULL,
#'   open_connection = open_databases,
#'   verbose = TRUE
#' )
#'
#' # 3. With the 2023 and 2024 files, naming all three databases.
#' list_candidate_drugs(
#'   smallest_doctors = 200,
#'   reference_path = "inputs/obgyn_reference_list.csv",
#'   link_paths = character(),
#'   last_year = 2024,
#'   table_path = "studies/candidate_drugs_2024.csv",
#'   database_paths = c(payments = "payments.duckdb", partd = "partd.duckdb",
#'                      partd_later = "medicare_partd_2023_2024.duckdb"),
#'   open_connection = open_databases,
#'   verbose = FALSE
#' )
#' }
list_candidate_drugs <- function(smallest_doctors = 200,
                                 reference_path = "inputs/obgyn_reference_list.csv",
                                 link_paths = character(), last_year = 2022,
                                 table_path = NULL, database_paths = NULL,
                                 open_connection = open_databases, verbose = TRUE) {
  assertthat::assert_that(assertthat::is.count(smallest_doctors), smallest_doctors > 10,
    msg = "smallest_doctors must be over 10, so that no small group is shown")
  assertthat::assert_that(assertthat::is.string(reference_path),
                          file.exists(reference_path), msg = "No reference list there")
  assertthat::assert_that(is.character(link_paths), all(file.exists(link_paths)),
                          last_year %in% 2016:2024, is.function(open_connection),
                          assertthat::is.flag(verbose))
  settings <- c(study_rules(), list(data_years = 2013:last_year,
                                    specialty_years = 2013:2014))
  log_step(verbose, "Products paid about to at least ", smallest_doctors,
           " OBGYNs, 2013 to ", last_year)
  if (is.null(database_paths)) database_paths <- find_study_databases(settings, verbose)
  connection <- open_connection(database_paths)
  on.exit(DBI::dbDisconnect(connection, shutdown = TRUE), add = TRUE)
  sources <- describe_sources(connection, settings, verbose)
  load_study_group(connection, sources$partd_tables, reference_path, settings)
  load_prescriber(connection, sources$partd_tables)
  build_profile_lookup(connection, sources$payment_tables, link_paths, verbose)
  load_op(connection, dplyr::filter(sources$payment_tables,
                                    .data$program_year %in% settings$data_years))
  split_payments(connection)
  candidates <- count_candidates(connection, smallest_doctors)
  log_table(verbose, "Products, most paid doctors first", candidates)
  if (!is.null(table_path)) {
    write_table(candidates, sub("[.]csv$", "", basename(table_path)),
                dirname(table_path), verbose)
  }
  candidates
}

# Each side is counted first and joined by name after, so no doctor is on both sides.
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr across all_of mutate
#' @importFrom tibble as_tibble
#' @noRd
count_candidates <- function(connection, smallest_doctors) {
  clean_name <- "trim(regexp_replace(DrugName, '[^a-z0-9 /&+.,-]', '', 'g'))"
  tibble::as_tibble(DBI::dbGetQuery(connection, sprintf(paste(
    "WITH paid AS (SELECT %1$s AS product_name, COUNT(DISTINCT NPI) AS doctors_paid,",
    "MIN(Year) AS first_year_paid, MAX(Year) AS last_year_paid FROM PaySum",
    "WHERE DrugName IS NOT NULL GROUP BY 1),",
    "prescribed AS (SELECT %1$s AS product_name,",
    "COUNT(DISTINCT NPI) AS doctors_prescribing, MIN(Year) AS first_year_prescribed,",
    "MAX(Year) AS last_year_prescribed FROM Prescriber GROUP BY 1)",
    "SELECT paid.*, COALESCE(doctors_prescribing, 0) AS doctors_prescribing,",
    "first_year_prescribed, last_year_prescribed FROM paid LEFT JOIN prescribed",
    "USING (product_name) WHERE doctors_paid >= %2$d AND length(product_name) > 0",
    "ORDER BY doctors_paid DESC, product_name"), clean_name,
    as.integer(smallest_doctors)))) |>
    hide_small_counts("doctors_prescribing")
}
