# Addendum 8, parts 3 and 5: food and beverage payments for Myrbetriq, one row for each,
# with Myrbetriq's even share of the dollars.
#' @importFrom DBI dbGetQuery
#' @importFrom dplyr mutate
#' @importFrom tibble as_tibble
#' @noRd
load_food_payments <- function(connection) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "WITH one_payment AS (SELECT payment_id, NPI, payment_date, SUM(TotalPay) AS dollars",
    "FROM PaySum_combined WHERE Drug = 'myrbetriq' AND payment_date IS NOT NULL",
    "AND NPI IN (SELECT NPI FROM StudyGroup) GROUP BY 1, 2, 3)",
    "SELECT one_payment.NPI AS npi, one_payment.payment_date AS payment_date,",
    "OP.nature AS payment_type, one_payment.dollars AS dollars",
    "FROM one_payment JOIN OP USING (payment_id)",
    "WHERE OP.nature = 'food and beverage' ORDER BY 1, 2, one_payment.payment_id"))) |>
    dplyr::mutate(payment_date = as.Date(.data$payment_date),
                  dollars = as.numeric(.data$dollars))
}

#' @importFrom dplyr arrange filter left_join mutate row_number summarise
#' @noRd
count_first_and_later <- function(payments) {
  food <- payments |>
    dplyr::filter(.data$payment_type == "food and beverage") |>
    dplyr::arrange(.data$npi, .data$payment_date) |>
    dplyr::mutate(is_first = dplyr::row_number() == 1, .by = "npi") |>
    dplyr::mutate(payment_year = as.integer(format(.data$payment_date, "%Y")))
  per_doctor <- food |>
    dplyr::summarise(payments = dplyr::n(), .by = c("payment_year", "npi")) |>
    dplyr::summarise(per_doctor_lower = find_quartiles(.data$payments)$lower,
                     per_doctor_median = find_quartiles(.data$payments)$median,
                     per_doctor_upper = find_quartiles(.data$payments)$upper,
                     .by = "payment_year")
  food |>
    dplyr::summarise(
      doctors = dplyr::n_distinct(.data$npi), first_payments = sum(.data$is_first),
      later_payments = sum(!.data$is_first),
      payment_lower = find_quartiles(.data$dollars)$lower,
      payment_median = find_quartiles(.data$dollars)$median,
      payment_upper = find_quartiles(.data$dollars)$upper, .by = "payment_year") |>
    dplyr::left_join(per_doctor, by = "payment_year", relationship = "one-to-one") |>
    dplyr::arrange(.data$payment_year)
}

# When one half is 10 or fewer, the other half goes too, because the total is known.
#' @importFrom dplyr across mutate starts_with
#' @noRd
hide_first_and_later <- function(by_year) {
  few <- \(counts) counts >= 1 & counts <= 10
  returning <- by_year$doctors - by_year$first_payments
  gone <- few(by_year$first_payments) | few(by_year$later_payments) | few(returning)
  few_doctors <- few(by_year$doctors)
  dplyr::mutate(by_year,
    dplyr::across(c("first_payments", "later_payments"), \(counts)
      ifelse(gone | few_doctors, "not shown", as.character(counts))),
    dplyr::across(dplyr::starts_with(c("payment_l", "payment_m", "payment_u",
                                       "per_doctor")), \(values)
      ifelse(few_doctors, NA_real_, round(values, 2))),
    doctors = ifelse(few_doctors, "1 to 10", as.character(.data$doctors)))
}
