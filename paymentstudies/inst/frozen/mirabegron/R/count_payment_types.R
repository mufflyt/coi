# Addendum 7, description only: every payment to a study OBGYN that names Myrbetriq, by
# calendar year and by the type the company gave it, in Open Payments' own words. A
# payment that names several products gives Myrbetriq its even share of the dollars, as
# in the rest of the study, and counts once.
#' @importFrom DBI dbGetQuery
#' @importFrom tibble as_tibble
#' @noRd
load_payment_types <- function(connection) {
  tibble::as_tibble(DBI::dbGetQuery(connection, paste(
    "WITH one_payment AS (SELECT payment_id, NPI, payment_date, SUM(TotalPay) AS dollars",
    "FROM PaySum_combined WHERE Drug = 'myrbetriq' AND payment_date IS NOT NULL",
    "AND NPI IN (SELECT NPI FROM StudyGroup) GROUP BY 1, 2, 3)",
    "SELECT one_payment.NPI AS npi,",
    "CAST(year(one_payment.payment_date) AS INTEGER) AS payment_year,",
    "COALESCE(OP.nature, 'not stated') AS payment_type,",
    "COUNT(*) AS payments, SUM(one_payment.dollars) AS dollars",
    "FROM one_payment JOIN OP USING (payment_id) GROUP BY 1, 2, 3 ORDER BY 1, 2, 3")))
}

#' @importFrom dplyr arrange desc n_distinct summarise
#' @noRd
count_payment_types <- function(doctor_types) {
  doctor_types |>
    dplyr::summarise(doctors = dplyr::n_distinct(.data$npi),
                     payments = sum(.data$payments), dollars = sum(.data$dollars),
                     .by = c("payment_year", "payment_type")) |>
    dplyr::arrange(.data$payment_year, dplyr::desc(.data$payments))
}

# A type that went to 10 or fewer doctors in a year is added to "all other types" for
# that year. If that is still 10 or fewer doctors, it is only said to exist.
#' @importFrom dplyr filter if_else inner_join mutate
#' @noRd
hide_payment_types <- function(doctor_types) {
  small <- count_payment_types(doctor_types) |>
    dplyr::filter(.data$doctors <= 10) |>
    dplyr::mutate(is_small = TRUE) |>
    dplyr::select("payment_year", "payment_type", "is_small")
  doctor_types |>
    dplyr::left_join(small, by = c("payment_year", "payment_type"),
                     relationship = "many-to-one") |>
    dplyr::mutate(payment_type = dplyr::if_else(.data$is_small %in% TRUE,
                                                "all other types", .data$payment_type)) |>
    count_payment_types() |>
    dplyr::mutate(
      few = .data$doctors <= 10,
      dollars = dplyr::if_else(.data$few, NA_real_, round(as.numeric(.data$dollars), 2)),
      payments = dplyr::if_else(.data$few, "not shown", as.character(.data$payments)),
      doctors = dplyr::if_else(.data$few, "1 to 10", as.character(.data$doctors))) |>
    dplyr::select(-"few")
}
