# First payment of one kind for each doctor, and whether it fell in the clean
# period. Months before the clean period are ignored.
#' @importFrom dplyr filter summarise
#' @noRd
find_first_payments <- function(payment_months, exposure, clean_months) {
  counted <- dplyr::filter(payment_months, .data[[exposure]] > 0,
                           .data$payment_month >= clean_months[1])
  if (nrow(counted) == 0) {
    return(tibble::tibble(npi = character(), first_payment = as.Date(character()),
                          paid_in_clean_period = logical(),
                          first_payment_year = integer(), first_payment_month = integer()))
  }
  counted |>
    dplyr::summarise(first_payment = min(.data$payment_month), .by = "npi") |>
    dplyr::mutate(paid_in_clean_period = .data$first_payment <= clean_months[2],
                  first_payment_year = as.integer(format(.data$first_payment, "%Y")),
                  first_payment_month = as.integer(format(.data$first_payment, "%m")))
}

# One row for each payment year. With the defaults a payment in 2018 is read in
# 2019, measured against 2017, and compared with doctors unpaid through 2019.
#' @importFrom tibble tibble
#' @noRd
yearly_comparisons <- function(payment_years, base_offset = -1, outcome_offset = 1) {
  tibble::tibble(
    comparison_id = as.character(payment_years), payment_year = payment_years,
    first_month = 1, last_month = 12,
    base_year = payment_years + base_offset,
    outcome_year = payment_years + outcome_offset,
    unpaid_through = payment_years + 1,
    active_from = pmin(.data$base_year, payment_years - 1),
    active_through = payment_years + 1)
}

# The years in which the files can say something about the drug: not before its last
# year off the market, not before Medicare covered it, not after a generic arrived and
# not beyond the files. For mirabegron that is every year, 2013 to 2022.
#' @noRd
can_measure <- function(years, settings) {
  years >= settings$first_usable_year & years <= settings$last_read_year
}

# Figure 1 of Addendum 1. One row for each payment year whose files reach the
# wanted year, always measured against the year before the payment. Doctors are
# active from the first to the last year used, and comparison doctors stay unpaid
# through the last one.
#' @importFrom dplyr mutate
#' @noRd
event_comparisons <- function(settings, event_year,
                              payment_years = settings$payment_years) {
  can_read <- can_measure(payment_years + event_year, settings) &
    can_measure(payment_years - 1, settings)
  yearly_comparisons(payment_years[can_read], -1, event_year) |>
    dplyr::mutate(
      unpaid_through = pmax(.data$unpaid_through, .data$outcome_year),
      active_from = pmin(.data$active_from, .data$outcome_year),
      active_through = pmax(.data$active_through, .data$outcome_year))
}

# Payments whose measured year is close to the next twelve months: October to
# December read in the next year, January to March read in the same year.
#' @importFrom dplyr bind_rows mutate
#' @noRd
twelve_month_comparisons <- function(payment_years) {
  late_payments <- yearly_comparisons(payment_years) |>
    dplyr::mutate(first_month = 10, comparison_id = paste(.data$comparison_id, "Q4"))
  early_payments <- yearly_comparisons(payment_years, outcome_offset = 0) |>
    dplyr::mutate(last_month = 3, unpaid_through = .data$payment_year,
                  active_through = .data$payment_year,
                  comparison_id = paste(.data$comparison_id, "Q1"))
  dplyr::bind_rows(late_payments, early_payments)
}

# The earlier-trend version of any set of comparisons: the same doctors' groups,
# read from two years before the payment to one year before.
#' @importFrom dplyr mutate
#' @noRd
shift_to_earlier <- function(comparisons) {
  dplyr::mutate(comparisons, base_year = .data$payment_year - 2,
                outcome_year = .data$payment_year - 1, active_from = .data$base_year)
}

# Part 1 of Addendum 4. Every point uses the same doctors: active in each year from
# four before the payment to one after, and compared with doctors unpaid through
# the year after.
#' @noRd
long_trend_years <- function() c(-4, -3, -2, 0, 1)

#' @noRd
long_payment_years <- function(settings) {
  settings$payment_years[can_measure(settings$payment_years + min(long_trend_years()),
                                     settings)]
}

#' @importFrom dplyr mutate
#' @noRd
fixed_group_comparisons <- function(payment_years, event_year) {
  yearly_comparisons(payment_years, -1, event_year) |>
    dplyr::mutate(unpaid_through = payment_years + 1,
                  active_from = payment_years + min(long_trend_years()),
                  active_through = payment_years + max(long_trend_years()))
}

# What counts as the outcome in one doctor-year. sees_the_drug() is the plan's
# primary outcome. The others belong to Addendum 1.
#' @noRd
sees_the_drug <- function(doctor_years) doctor_years$drug_claims > 0

#' @noRd
claims_at_least <- function(cutoff) {
  \(doctor_years) doctor_years$drug_claims >= cutoff
}

#' @noRd
sees_other_class_drug <- function(doctor_years) {
  doctor_years$class_claims - doctor_years$drug_claims > 0
}

#' @noRd
sees_control_drug <- function(doctor_years) doctor_years$control_claims > 0

# The drug's share of visible claims for its class. A hidden count is read as
# hidden_count, 0 or 10. With no visible claim for the class the share is missing.
#' @noRd
share_of_class <- function(hidden_count) {
  \(doctor_years) {
    hidden <- doctor_years$drug_claims == 0
    of_the_drug <- ifelse(hidden, hidden_count, doctor_years$drug_claims)
    whole_class <- doctor_years$class_claims + ifelse(hidden, hidden_count, 0)
    ifelse(doctor_years$class_claims > 0, of_the_drug / whole_class, NA_real_)
  }
}

# Change in the outcome for doctors active in every year the comparison needs. A
# doctor with no Part D row in a year was not active. The outcome is visible
# prescribing of the drug unless an added analysis asks for another.
#' @importFrom dplyr filter mutate summarise
#' @noRd
measure_changes <- function(doctor_years, comparison, keep_stopped,
                            measure = sees_the_drug) {
  needed_years <- seq(comparison$active_from,
                      if (keep_stopped) comparison$payment_year else
                        comparison$active_through)
  value_in <- \(measured, in_year) if (is.logical(measured)) any(measured[in_year]) else
    sum(measured[in_year])
  doctor_years |>
    dplyr::filter(.data$service_year %in% union(needed_years, comparison$outcome_year)) |>
    dplyr::mutate(measured = measure(doctor_years[
      doctor_years$service_year %in% union(needed_years, comparison$outcome_year), ])) |>
    dplyr::summarise(
      active_years = sum(.data$service_year %in% needed_years),
      before = value_in(.data$measured, .data$service_year == comparison$base_year),
      after = value_in(.data$measured, .data$service_year == comparison$outcome_year),
      .by = "npi") |>
    dplyr::filter(.data$active_years == length(needed_years),
                  !is.na(.data$before), !is.na(.data$after)) |>
    dplyr::mutate(change = as.numeric(.data$after) - as.numeric(.data$before))
}

# One row for each doctor: traits, early claim counts and first payment.
#' @importFrom dplyr coalesce filter left_join mutate summarise
#' @noRd
describe_doctors <- function(records, settings, exposure, clean_months) {
  early_claims <- records$doctor_years |>
    dplyr::filter(.data$service_year %in% settings$eligibility_years) |>
    dplyr::summarise(early_class_claims = mean(.data$class_claims),
                     early_total_claims = mean(.data$total_claims), .by = "npi")
  records$doctor_traits |>
    dplyr::left_join(early_claims, by = "npi", relationship = "one-to-one") |>
    dplyr::left_join(find_first_payments(records$payment_months, exposure, clean_months),
                     by = "npi", relationship = "one-to-one") |>
    dplyr::mutate(
      early_class_claims = dplyr::coalesce(.data$early_class_claims, 0),
      log_class_claims = log1p(.data$early_class_claims),
      log_total_claims = log1p(dplyr::coalesce(.data$early_total_claims, 0)),
      paid_in_clean_period = dplyr::coalesce(.data$paid_in_clean_period, FALSE))
}

# Newly paid doctors and their comparison doctors for every payment year, one
# row for each doctor in each comparison. leave_out_paid names another kind of payment.
# Doctors who had one by the end of a comparison are left out of it.
#' @importFrom dplyr anti_join filter inner_join mutate select
#' @importFrom purrr map
#' @importFrom purrr list_rbind
#' @noRd
stack_comparisons <- function(records, comparisons, settings,
                              exposure = "n_drug",
                              clean_months = settings$clean_months,
                              need_class_drug = settings$need_class_drug,
                              keep_stopped = FALSE, measure = sees_the_drug,
                              leave_out_paid = if (exposure != "n_drug") "n_drug") {
  doctors <- describe_doctors(records, settings, exposure, clean_months) |>
    dplyr::filter(!.data$paid_in_clean_period,
                  !need_class_drug | .data$early_class_claims > 0)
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
    if (!is.null(leave_out_paid)) {
      paid_by_then <- find_first_payments(records$payment_months, leave_out_paid,
                                          as.Date(c("2013-08-01", "2013-08-01"))) |>
        dplyr::filter(.data$first_payment_year <= comparison$unpaid_through)
      in_comparison <- dplyr::anti_join(in_comparison, paid_by_then, by = "npi")
    }
    dplyr::inner_join(in_comparison,
                      measure_changes(records$doctor_years, comparison, keep_stopped,
                                      measure),
                      by = "npi", relationship = "one-to-one")
  }) |>
    purrr::list_rbind() |>
    dplyr::select("npi", "comparison_id", "paid", "before", "after", "change",
                  "subspecialty", "gender", "region", "log_class_claims",
                  "log_total_claims")
}

# Newly paid doctors only, for Addendum 2. "paid" is turned into "first paid from
# January to June", so the plan's estimate compares early with late within each
# calendar year.
#' @importFrom dplyr filter left_join mutate select
#' @noRd
stack_early_and_late <- function(records, comparisons, settings, last_early_month = 6) {
  first_months <- find_first_payments(records$payment_months, "n_drug",
                                      settings$clean_months) |>
    dplyr::select("npi", "first_payment_month")
  stack_comparisons(records, comparisons, settings) |>
    dplyr::filter(.data$paid) |>
    dplyr::left_join(first_months, by = "npi", relationship = "many-to-one") |>
    dplyr::mutate(paid = .data$first_payment_month <= last_early_month) |>
    dplyr::select(-"first_payment_month")
}

# Comparison doctors who had a first payment about the drug later, up to the last year
# loaded. Every comparison doctor is already unpaid through the outcome year.
#' @importFrom dplyr filter
#' @noRd
keep_later_paid <- function(stacked, records, settings) {
  ever_paid <- find_first_payments(records$payment_months, "n_drug",
                                   settings$clean_months)$npi
  dplyr::filter(stacked, .data$paid | .data$npi %in% ever_paid)
}

# History with the drug for the same-history analysis of Addendum 1: visible one and
# two years before the payment, and claims the year before. Doctors must have been
# active two years before as well.
#' @noRd
history_columns <- function() {
  c("seen_one_before", "seen_two_before", "seen_both_before", "log_claims_before")
}

#' @importFrom dplyr inner_join mutate select transmute
#' @noRd
add_history <- function(stacked, records) {
  years_back <- \(n_back) dplyr::transmute(records$doctor_years, .data$npi,
    comparison_id = as.character(.data$service_year + n_back),
    claims = .data$drug_claims)
  stacked |>
    dplyr::inner_join(years_back(1), by = c("npi", "comparison_id"),
                      relationship = "one-to-one") |>
    dplyr::inner_join(years_back(2), by = c("npi", "comparison_id"),
                      relationship = "one-to-one", suffix = c("_one", "_two")) |>
    dplyr::mutate(seen_one_before = as.numeric(.data$claims_one > 0),
                  seen_two_before = as.numeric(.data$claims_two > 0),
                  seen_both_before = .data$seen_one_before * .data$seen_two_before,
                  log_claims_before = log1p(.data$claims_one)) |>
    dplyr::select(-"claims_one", -"claims_two")
}

# Doctors with no visible claim for the drug in either year before the payment.
#' @importFrom dplyr filter
#' @noRd
keep_new_starters <- function(with_history) {
  dplyr::filter(with_history, .data$seen_one_before == 0, .data$seen_two_before == 0)
}

# Contact with industry in the calendar year before the payment year, for
# Addendum 2. Comparison doctors are read in the same year.
#' @noRd
contact_columns <- function() c("any_contact", "log_contact", "any_related")

#' @importFrom dplyr coalesce left_join mutate select transmute
#' @noRd
add_contact <- function(stacked, records) {
  year_before <- dplyr::transmute(records$contact_years, .data$npi,
    comparison_id = as.character(.data$contact_year + 1), .data$n_contact,
    .data$n_related)
  stacked |>
    dplyr::left_join(year_before, by = c("npi", "comparison_id"),
                     relationship = "one-to-one") |>
    dplyr::mutate(
      any_contact = as.numeric(dplyr::coalesce(.data$n_contact, 0) > 0),
      log_contact = log1p(dplyr::coalesce(.data$n_contact, 0)),
      any_related = as.numeric(dplyr::coalesce(.data$n_related, 0) > 0)) |>
    dplyr::select(-"n_contact", -"n_related")
}

#' @importFrom dplyr filter
#' @noRd
keep_in_contact <- function(with_contact) {
  dplyr::filter(with_contact, .data$any_contact == 1)
}

# Splits the paid doctors by what their payments about the drug were for and by how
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

# Cuts amounts into quarters. Quarters that share a boundary become one group.
# Labels give the cut points only, never the largest single amount.
#' @noRd
cut_into_quarters <- function(amounts, prefix = "") {
  if (length(amounts) == 0) return(factor(character()))
  cut_points <- unique(stats::quantile(amounts, c(0.25, 0.5, 0.75), names = FALSE))
  cut_points <- cut_points[cut_points < max(amounts)]
  shown <- paste0(prefix, format(round(cut_points, 2), trim = TRUE, drop0trailing = TRUE))
  if (length(cut_points) == 0) return(factor(rep("all the same", length(amounts))))
  group_names <- c(paste("up to", shown[1]),
                   if (length(shown) > 1) paste("more than", utils::head(shown, -1),
                                                "up to", shown[-1]),
                   paste("more than", utils::tail(shown, 1)))
  droplevels(cut(amounts, c(-Inf, cut_points, Inf), labels = group_names))
}
