# Payments that name a product and don't name Myrbetriq, by doctor and calendar
# year, for Addendum 2. A payment that names several products counts once.
#' @importFrom DBI dbGetQuery
#' @importFrom tibble as_tibble tibble
#' @noRd
load_contact_years <- function(connection, verbose) {
  contact_years <- tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "WITH payment AS (SELECT payment_id, NPI, payment_date,",
    "COALESCE(bool_or(Drug = 'myrbetriq'), false) AS names_myrbetriq,",
    "COALESCE(bool_or(Drug = 'vesicare'), false) AS names_vesicare,",
    "MAX(DrugCount) AS DrugCount FROM PaySum_combined GROUP BY 1, 2, 3)",
    "SELECT NPI AS npi, CAST(year(payment_date) AS INTEGER) AS contact_year,",
    "COUNT(*) AS n_contact, COUNT(*) FILTER (names_vesicare) AS n_vesicare",
    "FROM payment WHERE payment_date IS NOT NULL AND DrugCount > 0",
    "AND NOT names_myrbetriq GROUP BY 1, 2 ORDER BY 1, 2")))
  if (nrow(contact_years) == 0) {
    contact_years <- tibble::tibble(npi = character(), contact_year = numeric(),
                                    n_contact = numeric(), n_vesicare = numeric())
  }
  log_step(verbose, "Found payments about other products in ", nrow(contact_years),
           " doctor-years, ", sum(contact_years$n_contact), " payments in all")
  contact_years
}
