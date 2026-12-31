# The main analysis again in everyone first paid from 2017, and in those active in
# every year of the long trend, so that a change from picking doctors can be seen.
#' @importFrom purrr imap list_rbind
#' @noRd
estimate_later_paid <- function(records, settings, smallest_subgroup,
                                payment_years = long_payment_years()) {
  every_later <- yearly_comparisons(payment_years)
  first_paid <- paste("First paid", min(payment_years), "to", max(payment_years))
  purrr::imap(stats::setNames(
    list(every_later, shift_to_earlier(every_later),
         fixed_group_comparisons(payment_years, 1)),
    c(paste0(first_paid, ", main analysis"), paste0(first_paid, ", earlier trend"),
      "Active in every year, main analysis")), \(comparisons, analysis)
      estimate_if_enough(stack_comparisons(records, comparisons, settings), analysis,
                         settings, FALSE, smallest_subgroup)) |>
    purrr::list_rbind() |>
    hide_small_shares()
}

# Group sizes are shown beside each other, so close ones are put in words. The
# earlier trend's own group is not counted out for the same reason.
#' @importFrom dplyr bind_rows mutate select
#' @noRd
summarise_long_trend <- function(long_trend, later_paid) {
  slope <- tibble::tibble(analysis = "Active in every year, yearly earlier trend",
    paid_doctors = long_trend$paid_doctors,
    comparison_doctors = long_trend$comparison_doctors,
    difference = long_trend$slope$yearly_change, low = long_trend$slope$low,
    high = long_trend$slope$high)
  early_band <- tibble::tibble(
    analysis = paste("Active in every year, joint band of the earlier points, year",
                     long_trend$early_band$event_year),
    difference = long_trend$points$difference[
      match(long_trend$early_band$event_year, long_trend$points$event_year)],
    low = long_trend$early_band$low, high = long_trend$early_band$high)
  main_row <- later_paid[1, ]
  dplyr::bind_rows(later_paid, slope) |>
    dplyr::mutate(
      paid_doctors = show_group_size(.data$paid_doctors, main_row$paid_doctors),
      comparison_doctors = show_group_size(.data$comparison_doctors,
                                           main_row$comparison_doctors)) |>
    dplyr::bind_rows(early_band) |>
    dplyr::select(-"crude_difference")
}

#' @noRd
show_group_size <- function(doctor_counts, shown_count) {
  ifelse(doctor_counts >= 1 & doctor_counts <= 10, "1 to 10",
         hide_close_counts(doctor_counts, shown_count))
}

# Every drug's own row is shown in full. A check on the same drug shows its group
# size only when it differs from the first row's by more than 10.
#' @importFrom dplyr group_by mutate
#' @noRd
hide_other_drugs <- function(other_drugs) {
  families <- c(vaginal_no_premarin = "vaginal_estrogens")
  family <- ifelse(other_drugs$drug %in% names(families),
                   families[other_drugs$drug], other_drugs$drug)
  first_row <- match(family, family)
  shares_hidden <- hide_small_shares(other_drugs)
  dplyr::mutate(shares_hidden,
    paid_doctors = show_group_size(other_drugs$paid_doctors,
                                   other_drugs$paid_doctors[first_row]),
    comparison_doctors = show_group_size(other_drugs$comparison_doctors,
                                         other_drugs$comparison_doctors[first_row]))
}

#' @importFrom tibble tibble
#' @noRd
read_addendum_4 <- function(long_trend, claims, other_drugs) {
  rbind(
    tibble::tibble(part = "1. Earlier trend", analysis = "First paid 2017 to 2021",
                   reading = read_long_trend(long_trend)),
    tibble::tibble(part = "2. Hidden counts", analysis = "Number of claims",
                   reading = read_claims(claims)),
    tibble::tibble(
      part = ifelse(other_drugs$in_holm, "3. Other drugs", "3. Added check"),
      analysis = other_drugs$analysis,
      reading = ifelse(other_drugs$note == "", other_drugs$reading,
                       paste0(other_drugs$reading, " ", other_drugs$note, "."))),
    tibble::tibble(part = "4. Protocol", analysis = "Eight classes, 2014 to 2017",
                   reading = "Cross-sectional. It can't show what came first."))
}
