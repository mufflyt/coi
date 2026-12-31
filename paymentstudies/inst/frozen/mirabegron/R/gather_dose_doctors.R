# One row for each newly paid doctor in Addendum 3: Myrbetriq dollars and payments
# in the calendar year of the first one, and claims before and after. Doctors
# come from the main analysis and must also have been active two years before.
#' @importFrom dplyr coalesce filter inner_join left_join mutate select
#' @noRd
gather_dose_doctors <- function(main_stack, records, settings) {
  paid_rows <- main_stack[main_stack$paid, setdiff(names(main_stack),
                                                   c("before", "after", "change"))]
  first_months <- find_first_payments(records$payment_months, "n_myrbetriq",
                                      settings$clean_months) |>
    dplyr::select("npi", "first_payment_month")
  claims_in <- \(n_after, suffix) {
    yearly <- records$doctor_years
    claims <- data.frame(
      npi = yearly$npi, comparison_id = as.character(yearly$service_year - n_after),
      myrbetriq = yearly$myrbetriq_claims,
      other_bladder = yearly$bladder_claims - yearly$myrbetriq_claims,
      nitrofurantoin = yearly$nitrofurantoin_claims)
    names(claims)[3:5] <- paste0(names(claims)[3:5], suffix)
    claims
  }
  paid_next_year <- records$payment_details |>
    dplyr::filter(.data$n_payments > 0) |>
    dplyr::mutate(comparison_id = as.character(.data$payment_year - 1),
                  paid_again = TRUE) |>
    dplyr::select("npi", "comparison_id", "paid_again")
  add_history(paid_rows, records) |>
    dplyr::inner_join(first_months, by = "npi", relationship = "one-to-one") |>
    dplyr::inner_join(
      dplyr::mutate(records$payment_details,
                    comparison_id = as.character(.data$payment_year)) |>
        dplyr::select("npi", "comparison_id", "n_payments", "dollars"),
      by = c("npi", "comparison_id"), relationship = "one-to-one") |>
    dplyr::inner_join(claims_in(1, "_after"), by = c("npi", "comparison_id")) |>
    dplyr::inner_join(claims_in(-1, "_one_before"), by = c("npi", "comparison_id")) |>
    dplyr::inner_join(claims_in(-2, "_two_before"), by = c("npi", "comparison_id")) |>
    dplyr::left_join(paid_next_year, by = c("npi", "comparison_id")) |>
    dplyr::mutate(paid_again = dplyr::coalesce(.data$paid_again, FALSE),
                  log_dollars = log2(pmax(.data$dollars, 1)),
                  log_payments = log2(.data$n_payments))
}
