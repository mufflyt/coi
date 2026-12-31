# The payment table of 3_2_Buld_Output R1.R, by month instead of year, so that a
# first payment and the clean period can be dated. A payment counts once for a
# drug however many of its product fields name it.
#' @importFrom DBI dbGetQuery
#' @importFrom tibble as_tibble
#' @noRd
build_payment_months <- function(connection) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "WITH payment AS (SELECT payment_id, NPI, payment_date,",
    "COALESCE(bool_or(Drug = 'myrbetriq'), false) AS names_myrbetriq,",
    "COALESCE(bool_or(Drug = 'vesicare'), false) AS names_vesicare,",
    "bool_or(Class IS NOT NULL) AS names_bladder_drug, MAX(DrugCount) AS DrugCount",
    "FROM PaySum_combined GROUP BY 1, 2, 3)",
    "SELECT NPI AS npi, CAST(date_trunc('month', payment_date) AS DATE) AS payment_month,",
    "COUNT(*) AS n_payments, COUNT(*) FILTER (names_myrbetriq) AS n_myrbetriq,",
    "COUNT(*) FILTER (names_vesicare) AS n_vesicare,",
    "COUNT(*) FILTER (DrugCount > 0 AND NOT names_bladder_drug) AS n_other",
    "FROM payment WHERE payment_date IS NOT NULL GROUP BY 1, 2 ORDER BY 1, 2")))
}
