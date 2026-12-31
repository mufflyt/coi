# What Addendum 1 needs beyond the main analysis: nitrofurantoin claims, and each
# doctor's Myrbetriq payments by calendar year with their dollars and what they
# were for. A payment that names several drugs gives Myrbetriq its even share.
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr coalesce left_join mutate
#' @importFrom tibble as_tibble
#' @noRd
load_added_records <- function(connection, records, verbose) {
  force(records)
  nitrofurantoin <- tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "SELECT NPI AS npi, Year AS service_year, SUM(TotalClaims) AS nitrofurantoin_claims",
    "FROM Prescriber_wClass WHERE contains(GenericName, 'nitrofurantoin')",
    "GROUP BY 1, 2 ORDER BY 1, 2")))
  payment_details <- tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "WITH one_payment AS (SELECT payment_id, NPI, payment_date, SUM(TotalPay) AS dollars",
    "FROM PaySum_combined WHERE Drug = 'myrbetriq' AND payment_date IS NOT NULL",
    "GROUP BY 1, 2, 3)",
    "SELECT one_payment.NPI AS npi,",
    "CAST(year(one_payment.payment_date) AS INTEGER) AS payment_year,",
    "COUNT(*) AS n_payments, SUM(dollars) AS dollars,",
    "COUNT(*) FILTER (contains(nature, 'food and beverage')) AS n_meals,",
    "COUNT(*) FILTER (regexp_matches(nature, 'consult|speaker|faculty|honorari'))",
    "AS n_speaking, COUNT(nature) AS n_with_nature",
    "FROM one_payment JOIN OP USING (payment_id) GROUP BY 1, 2 ORDER BY 1, 2")))
  log_step(verbose, "Found nitrofurantoin in ", nrow(nitrofurantoin),
           " doctor-years and Myrbetriq payments in ", nrow(payment_details),
           " doctor-years. Payments that say what they were for: ",
           sum(payment_details$n_with_nature), " of ", sum(payment_details$n_payments))
  if (nrow(nitrofurantoin) == 0) {
    nitrofurantoin <- tibble::tibble(npi = character(), service_year = numeric(),
                                     nitrofurantoin_claims = numeric())
  }
  records$doctor_years <- records$doctor_years |>
    dplyr::left_join(nitrofurantoin, by = c("npi", "service_year"),
                     relationship = "one-to-one") |>
    dplyr::mutate(nitrofurantoin_claims = dplyr::coalesce(.data$nitrofurantoin_claims, 0))
  records$payment_details <- payment_details
  records
}
