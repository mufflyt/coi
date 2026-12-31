# Splits the paid doctors by what their Myrbetriq payments were for and by how
# much they had, from the first one to the end of that calendar year. Every group
# keeps all the comparison doctors.
#' @importFrom dplyr case_when inner_join mutate
#' @noRd
describe_payments <- function(main_stack, records) {
  main_stack[main_stack$paid, c("npi", "comparison_id")] |>
    dplyr::mutate(payment_year = as.integer(.data$comparison_id)) |>
    dplyr::inner_join(records$payment_details, by = c("npi", "payment_year"),
                      relationship = "one-to-one") |>
    dplyr::mutate(
      payment_type = dplyr::case_when(
        .data$n_with_nature < .data$n_payments ~ "Not stated",
        .data$n_speaking > 0 ~ "Any speaking or consulting",
        .data$n_meals == .data$n_payments ~ "Meals only",
        .default = "Anything else"),
      number_group = cut_into_quarters(.data$n_payments),
      dollar_group = cut_into_quarters(.data$dollars, "$"))
}

#' @noRd
keep_paid_group <- function(main_stack, group_npis) {
  main_stack[!main_stack$paid | main_stack$npi %in% group_npis, ]
}
