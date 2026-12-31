# The prescription table of 3_2_Buld_Output R1.R, one row for each doctor and
# year. A year with no row stays absent, because cleandat() in the old models
# turned hidden counts into zeros.
#' @importFrom DBI dbGetQuery
#' @importFrom tibble as_tibble
#' @noRd
build_doctor_years <- function(connection) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT NPI AS npi, Year AS service_year, SUM(TotalClaims) AS total_claims,",
    "COALESCE(SUM(TotalClaims) FILTER (Class IS NOT NULL), 0) AS bladder_claims,",
    "COALESCE(SUM(TotalClaims) FILTER (Drug = 'myrbetriq'), 0) AS myrbetriq_claims,",
    "MIN(State) AS state FROM Prescriber_wClass GROUP BY 1, 2 ORDER BY 1, 2")))
}
