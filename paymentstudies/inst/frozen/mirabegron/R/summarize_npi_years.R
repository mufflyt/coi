#' @importFrom DBI dbGetQuery
#' @noRd
summarize_npi_years <- function(connection) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT Year AS program_year, COUNT(*) AS obgyn_payments,",
    "round(COUNT(file_npi) / COUNT(*), 4) AS npi_share,",
    "round(COUNT(NPI) / COUNT(*), 4) AS linked_share,",
    "COUNT(*) - COUNT(payment_date) AS unread_dates",
    "FROM OP_all WHERE specialty LIKE '%obstetrics & gynecology%'",
    "GROUP BY 1 ORDER BY 1")))
}
