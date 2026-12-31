# Addendum 8, part 5: medians with quartiles, by the same rule as Table 1's medians. The
# quartile is the smallest value with at least that share of the weight at or below it.
#' @noRd
find_quartiles <- function(values, row_weights = rep(1, length(values))) {
  by_size <- order(values)
  share_below <- cumsum(row_weights[by_size]) / sum(row_weights)
  at <- \(share) values[by_size][which(share_below >= share - 1e-12)[1]]
  list(lower = at(0.25), median = at(0.5), upper = at(0.75))
}

#' @importFrom dplyr inner_join mutate n_distinct
#' @importFrom purrr list_rbind map2 pmap
#' @importFrom tibble as_tibble tibble
#' @noRd
list_medians <- function(described, main_stack, records) {
  is_paid <- described$paid
  year_weights <- match_payment_years(described)
  chance <- predict_paid(build_design(main_stack), is_paid, rep(1, length(is_paid)))
  adjusted <- ifelse(is_paid, 1, chance / (1 - chance))
  in_year <- \(row_weights, keep) stats::ave(ifelse(keep, row_weights, 0),
                                             described$comparison_id, FUN = sum)
  adjusted <- ifelse(is_paid, 1, adjusted * in_year(rep(1, length(is_paid)), is_paid) /
                       in_year(adjusted, !is_paid))
  one_row <- \(measure, group, values, keep, row_weights = year_weights,
               only_visible = FALSE) {
    visible <- if (only_visible) values > 0 else rep(TRUE, length(values))
    tibble::tibble(
      measure = measure, group = group,
      doctors = dplyr::n_distinct(described$npi[keep & visible]),
      share_visible = if (only_visible)
        stats::weighted.mean(visible[keep], row_weights[keep]) else NA_real_,
      tibble::as_tibble(find_quartiles(values[keep & visible],
                                       row_weights[keep & visible])))
  }
  claims <- purrr::map2(
    c("the year before", "the year after"), c("claims_before", "claims_after"),
    \(when, column) purrr::map2(c("Newly paid", "Comparison"), c(TRUE, FALSE),
      \(group, side) one_row(paste0("Myrbetriq claims ", when, ", where 11 or more"),
                             group, described[[column]], is_paid == side,
                             only_visible = TRUE)) |> purrr::list_rbind()) |>
    purrr::list_rbind()
  early <- purrr::map2(
    c("Bladder drug claims a year, 2013 and 2014", "All visible claims a year, 2013 and 2014"),
    c("log_bladder_claims", "log_total_claims"), \(measure, column) {
      values <- expm1(main_stack[[column]])
      rbind(one_row(measure, "Newly paid", values, is_paid),
            one_row(measure, "Comparison", values, !is_paid),
            one_row(measure, "Comparison, adjusted", values, !is_paid, adjusted))
    }) |> purrr::list_rbind()
  first_year <- described[is_paid, c("npi", "comparison_id")] |>
    dplyr::mutate(payment_year = as.integer(.data$comparison_id)) |>
    dplyr::inner_join(records$payment_details, by = c("npi", "payment_year"),
                      relationship = "one-to-one")
  payments <- purrr::map2(
    c("Payments in the first calendar year", "Dollars in the first calendar year"),
    c("n_payments", "dollars"), \(measure, column) tibble::tibble(
      measure = measure, group = "Newly paid", doctors = nrow(first_year),
      share_visible = NA_real_,
      tibble::as_tibble(find_quartiles(first_year[[column]])))) |> purrr::list_rbind()
  rbind(payments, claims, early)
}

# A quartile that rests on 20 or fewer doctors could be one doctor's own number.
#' @importFrom dplyr across mutate
#' @noRd
hide_few_medians <- function(medians) {
  few <- medians$doctors <= 20
  dplyr::mutate(medians,
    dplyr::across(c("share_visible", "lower", "median", "upper"), \(values)
      ifelse(few, NA_real_, values)),
    doctors = ifelse(few, "20 or fewer", as.character(.data$doctors)))
}
