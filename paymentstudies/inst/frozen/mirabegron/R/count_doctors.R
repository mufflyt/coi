# How many doctors a study with the plan's own definitions would hold. It uses first
# payments, bladder drug claims in 2013 and 2014, and whether a doctor was active.
# It never uses who prescribed the studied drug: the outcome is a constant here.
#' @importFrom dplyr filter mutate n_distinct
#' @importFrom purrr list_rbind map
#' @importFrom tibble tibble
#' @noRd
count_doctors <- function(records, settings, payment_years = 2015:2023) {
  records$doctor_years$myrbetriq_claims <- NULL
  comparisons <- yearly_comparisons(payment_years)
  stacked <- stack_comparisons(records, comparisons, settings,
                               measure = \(rows) rep(TRUE, nrow(rows)))
  size_of <- \(rows) dplyr::n_distinct(rows$npi)
  by_year <- purrr::map(comparisons$comparison_id, \(one_year) {
    in_year <- dplyr::filter(stacked, .data$comparison_id == one_year)
    tibble::tibble(payment_year = as.integer(one_year),
                   paid_doctors = size_of(in_year[in_year$paid, ]),
                   comparison_doctors = size_of(in_year[!in_year$paid, ]))
  }) |> purrr::list_rbind()
  plan_years <- dplyr::filter(stacked,
                              .data$comparison_id %in% as.character(2015:2021))
  paid_through_2021 <- size_of(plan_years[plan_years$paid, ])
  comparison_through_2021 <- size_of(plan_years[!plan_years$paid, ])

  doctors <- describe_doctors(records, settings, "n_myrbetriq", settings$clean_months)
  early_years <- dplyr::filter(records$doctor_years,
                               .data$service_year %in% settings$eligibility_years)
  bladder <- dplyr::filter(doctors, .data$early_bladder_claims > 0)
  left <- dplyr::filter(bladder, !.data$paid_in_clean_period)
  first_paid <- \(years) sum(left$first_payment_year %in% years)
  steps <- tibble::tribble(
    ~step, ~doctors,
    "Urologists with a visible drug in 2013 or 2014", size_of(early_years),
    "A visible bladder drug in 2013 or 2014", nrow(bladder),
    "Paid about Myrbetriq by December 2014", sum(bladder$paid_in_clean_period),
    "Not paid about it by then", nrow(left),
    "First paid in 2015 to 2021", first_paid(2015:2021),
    "First paid in 2022 to 2024", first_paid(2022:2024),
    "Not paid about it by 2024", sum(is.na(left$first_payment_year)),
    "Newly paid and active, 2015 to 2021", paid_through_2021,
    "Comparison urologists, 2015 to 2021", comparison_through_2021)
  list(steps = steps, by_year = by_year, paid_through_2021 = paid_through_2021,
       comparison_through_2021 = comparison_through_2021)
}

# The rule fixed on the study page before the count ran.
#' @noRd
read_urologist_count <- function(linked_share, paid_doctors, comparison_doctors,
                                 smallest_link_share = 0.90, smallest_group = 200) {
  if (is.na(linked_share) || linked_share < smallest_link_share) {
    return(paste("Can't be used: too few of the 2013 and 2014 payment records of",
                 "urologists could be linked to a doctor."))
  }
  if (paid_doctors < smallest_group) {
    return("Pilot at most: fewer than 200 newly paid urologists.")
  }
  if (comparison_doctors < smallest_group) {
    return("Too few unpaid urologists to compare with: fewer than 200.")
  }
  "Enough doctors to plan a study: at least 200 on each side."
}
