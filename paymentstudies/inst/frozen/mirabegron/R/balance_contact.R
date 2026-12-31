# Standardized differences in contact with industry: before any adjustment, after
# the plan's adjustment, and after the one that adds contact. All three first give
# comparison doctors the paid doctors' mix of payment years.
#' @importFrom dplyr any_of n_distinct select
#' @importFrom purrr imap list_rbind
#' @importFrom tibble tibble
#' @noRd
balance_contact <- function(with_contact) {
  paid <- with_contact$paid
  year_total <- \(values) stats::ave(values, with_contact$comparison_id, FUN = sum)
  within_year <- \(row_weights) ifelse(paid, 1, row_weights *
    year_total(as.numeric(paid)) / year_total(ifelse(paid, 0, row_weights)))
  weights_from <- \(stacked) {
    chance <- predict_paid(build_design(stacked), paid, rep(1, length(paid)))
    within_year(chance / (1 - chance))
  }
  weights_before <- within_year(rep(1, length(paid)))
  weights_plan <- weights_from(dplyr::select(with_contact,
                                             -dplyr::any_of(contact_columns())))
  weights_added <- weights_from(with_contact)
  labels <- c(any_contact = "Any payment about another product, year before",
              log_contact = "Number of those payments, log scale",
              any_vesicare = "Any payment about Vesicare, year before")
  purrr::imap(labels, \(label, column) {
    values <- with_contact[[column]]
    gap_with <- \(row_weights) standardized_gap(values, paid, row_weights, weights_before)
    tibble::tibble(
      characteristic = unname(label), paid = mean(values[paid]),
      comparison = stats::weighted.mean(values[!paid], weights_before[!paid]),
      comparison_added = stats::weighted.mean(values[!paid], weights_added[!paid]),
      difference_before = gap_with(weights_before),
      difference_plan = gap_with(weights_plan), difference_added = gap_with(weights_added),
      paid_count = dplyr::n_distinct(with_contact$npi[paid & values > 0]),
      comparison_count = dplyr::n_distinct(with_contact$npi[!paid & values > 0]))
  }) |> purrr::list_rbind()
}
