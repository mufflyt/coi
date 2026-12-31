# Newly paid doctors and their comparison doctors for every payment year, one
# row for each doctor in each comparison.
#' @importFrom dplyr anti_join filter inner_join mutate select
#' @importFrom purrr map
#' @importFrom purrr list_rbind
#' @noRd
stack_comparisons <- function(records, comparisons, settings,
                              exposure = "n_myrbetriq",
                              clean_months = settings$clean_months,
                              need_bladder_drug = TRUE, keep_stopped = FALSE,
                              measure = sees_myrbetriq,
                              leave_out_myrbetriq = exposure != "n_myrbetriq") {
  doctors <- describe_doctors(records, settings, exposure, clean_months) |>
    dplyr::filter(!.data$paid_in_clean_period,
                  !need_bladder_drug | .data$early_bladder_claims > 0)
  purrr::map(seq_len(nrow(comparisons)), \(row_number) {
    comparison <- comparisons[row_number, ]
    in_comparison <- doctors |>
      dplyr::mutate(
        comparison_id = comparison$comparison_id,
        paid = .data$first_payment_year %in% comparison$payment_year &
          .data$first_payment_month %in% comparison$first_month:comparison$last_month,
        still_unpaid = is.na(.data$first_payment_year) |
          .data$first_payment_year > comparison$unpaid_through) |>
      dplyr::filter(.data$paid | .data$still_unpaid)
    if (leave_out_myrbetriq) {
      paid_about_myrbetriq <- find_first_payments(
        records$payment_months, "n_myrbetriq", as.Date(c("2013-08-01", "2013-08-01"))) |>
        dplyr::filter(.data$first_payment_year <= comparison$unpaid_through)
      in_comparison <- dplyr::anti_join(in_comparison, paid_about_myrbetriq, by = "npi")
    }
    dplyr::inner_join(in_comparison,
                      measure_changes(records$doctor_years, comparison, keep_stopped,
                                      measure),
                      by = "npi", relationship = "one-to-one")
  }) |>
    purrr::list_rbind() |>
    dplyr::select("npi", "comparison_id", "paid", "before", "after", "change",
                  "subspecialty", "gender", "region", "log_bladder_claims",
                  "log_total_claims")
}
