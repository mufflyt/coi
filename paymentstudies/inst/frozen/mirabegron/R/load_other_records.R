# Part 3 of Addendum 4: the records of the main analysis again, with claims and
# payments for each other drug beside them, and with 2023 and 2024 where they exist.
# It runs after the lock, so the main result never sees the later years.
#' @importFrom DBI dbExecute dbGetQuery
#' @importFrom dplyr across coalesce filter left_join mutate select
#' @importFrom tibble as_tibble
#' @importFrom tidyr pivot_wider
#' @noRd
load_other_records <- function(connection, sources, later_tables, drug_path,
                               payment_class_path, reference_doctors, verbose) {
  partd_tables <- dplyr::bind_rows(
    dplyr::mutate(sources$partd_tables, database_name = "partd"), later_tables)
  payment_tables <- dplyr::filter(sources$payment_tables,
    .data$program_year %in% partd_tables$service_year)
  partd_years <- intersect(partd_tables$service_year, payment_tables$program_year)
  partd_tables <- dplyr::filter(partd_tables, .data$service_year %in% partd_years)
  log_step(verbose, "Loading every drug again, ", min(partd_years), " to ",
           max(partd_years))
  load_prescriber(connection, partd_tables)
  load_op(connection, payment_tables)
  split_payments(connection)
  add_class(connection, payment_class_path)
  combine_payments(connection)
  DBI::dbExecute(connection, paste0(
    "CREATE OR REPLACE TABLE other_drugs AS SELECT drug, listed_name, ",
    "NULLIF(payment_must_name, '') AS payment_must_name FROM read_csv('",
    gsub("'", "''", drug_path), "', all_varchar = true, header = true)"))
  # DISTINCT, because a row can match a drug by its brand and by its generic name.
  drug_claims <- tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "WITH drug_names AS (SELECT DISTINCT DrugName, GenericName, drug FROM",
    "(SELECT DISTINCT DrugName, GenericName FROM Prescriber) AS names JOIN other_drugs",
    "ON contains(concat_ws(' | ', DrugName, GenericName), listed_name))",
    "SELECT NPI AS npi, Year AS service_year, drug, SUM(TotalClaims) AS claims",
    "FROM Prescriber JOIN drug_names",
    "ON Prescriber.DrugName IS NOT DISTINCT FROM drug_names.DrugName",
    "AND Prescriber.GenericName IS NOT DISTINCT FROM drug_names.GenericName",
    "GROUP BY 1, 2, 3 ORDER BY 1, 2, 3")))
  drug_payments <- tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "WITH drug_names AS (SELECT DISTINCT DrugName, drug FROM",
    "(SELECT DISTINCT DrugName FROM PaySum WHERE DrugName IS NOT NULL) AS names",
    "JOIN other_drugs ON contains(DrugName, listed_name) AND (payment_must_name IS NULL",
    "OR regexp_matches(DrugName, payment_must_name)))",
    "SELECT NPI AS npi, CAST(date_trunc('month', payment_date) AS DATE) AS payment_month,",
    "drug, COUNT(DISTINCT payment_id) AS n_named FROM PaySum JOIN drug_names",
    "USING (DrugName) WHERE payment_date IS NOT NULL AND NPI IS NOT NULL",
    "GROUP BY 1, 2, 3 ORDER BY 1, 2, 3")))
  every_drug <- unique(readr::read_csv(drug_path, show_col_types = FALSE)$drug)
  widen <- \(long_table, value_column, prefix) {
    wide <- tidyr::pivot_wider(long_table, names_from = "drug",
                               values_from = dplyr::all_of(value_column),
                               names_prefix = prefix, values_fill = 0)
    for (column in setdiff(paste0(prefix, every_drug), names(wide))) {
      wide[[column]] <- rep(0, nrow(wide))
    }
    wide
  }
  doctor_years <- build_doctor_years(connection) |>
    join_counts(widen(drug_claims, "claims", "claims_"), c("npi", "service_year"))
  payment_months <- build_payment_months(connection) |>
    dplyr::select(-"n_vesicare") |>
    join_counts(widen(drug_payments, "n_named", "n_"), c("npi", "payment_month"))
  log_step(verbose, "Found other-drug claims in ", nrow(drug_claims),
           " doctor-years and payments in ", nrow(drug_payments), " doctor-months")
  list(doctor_years = doctor_years, payment_months = payment_months,
       doctor_traits = tidy_doctor_traits(doctor_years, reference_doctors),
       partd_years = partd_years)
}

# Adds counts to the rows they belong to. No row there means a count of zero.
#' @noRd
join_counts <- function(records_table, counts, keys) {
  if (nrow(counts) == 0) {
    counts <- counts[, setdiff(names(counts), keys)]
    records_table[names(counts)] <- 0
    return(records_table)
  }
  dplyr::left_join(records_table, counts, by = keys, relationship = "one-to-one") |>
    dplyr::mutate(dplyr::across(dplyr::all_of(setdiff(names(counts), keys)),
                                \(count) dplyr::coalesce(count, 0)))
}

# The tables of the optional database that holds only 2023 and 2024.
#' @importFrom assertthat assert_that
#' @importFrom purrr map_dbl
#' @noRd
describe_later_partd <- function(connection, verbose) {
  later_columns <- DBI::dbGetQuery(connection, paste(
    "SELECT table_name, column_name FROM duckdb_columns()",
    "WHERE database_name = 'partd_later'"))
  if (nrow(later_columns) == 0) {
    log_step(verbose, "No 2023 or 2024 Part D files. Gemtesa is read for 2021 only")
    return(NULL)
  }
  with_drugs <- unique(later_columns$table_name[later_columns$column_name == "Gnrc_Name"])
  later_tables <- tibble::tibble(
    table_name = with_drugs, service_year = purrr::map_dbl(with_drugs, extract_part_d_year),
    database_name = "partd_later")
  assertthat::assert_that(all(later_tables$service_year %in% 2023:2024),
                          !anyDuplicated(later_tables$service_year),
                          msg = "The later database may hold only 2023 and 2024, once each")
  log_table(verbose, "Later Part D tables", later_tables)
  later_tables
}
